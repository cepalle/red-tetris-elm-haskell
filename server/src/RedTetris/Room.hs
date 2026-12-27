-- | A room as a pure state machine.
--
-- Every command is an 'Act': it may refuse, it updates the 'Room', and it
-- emits 'Signal's for the outside world. No IO, no clocks and no sockets, so
-- whole matches can be played in a unit test.
module RedTetris.Room
  ( -- * State
    ChatLine (..)
  , Control (..)
  , Phase (..)
  , PlayerId (..)
  , Result (..)
  , Room (name, options, phase, elapsed, seats, host, chatLog)
  , Seat (..)
  , Stage (..)
  , deserted
  , humans
  , newRoom
  , running
  , shownRows

    -- * Commands
  , Act
  , OptionsPatch (..)
  , Refusal (..)
  , Signal (..)
  , addBot
  , chat
  , countdownStep
  , join
  , kick
  , leave
  , move
  , perform
  , refusal
  , setOptions
  , start
  , tick
  , tickLength
  , toggleSpectate
  ) where

import Control.Monad (forM_, unless, when)
import Control.Monad.Except (ExceptT, runExceptT, throwError)
import Control.Monad.RWS.CPS (RWS, runRWS)
import Control.Monad.State.Class (get, gets, modify', state)
import Control.Monad.Writer.Class (tell)
import Data.List (find, sortOn)
import Data.Maybe (fromMaybe)
import Data.Ord (Down (..))
import Data.Sequence (Seq, (|>))
import Data.Sequence qualified as Seq
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word32)
import RedTetris.Board qualified as Board
import RedTetris.Bot (Difficulty, actionInterval, plan)
import RedTetris.Engine (Action, Attack (..), Fx (..), Game (..), Outcome (..), Step (..), act, newGame, receive)
import RedTetris.Engine qualified as Engine
import RedTetris.Rng (Rng, below, fromSeed, pieces)
import RedTetris.Rules

newtype PlayerId = PlayerId Text
  deriving stock (Eq, Ord, Show)

data Room = Room
  { name :: Text
  , options :: Options
  , phase :: Phase
  , -- | Match time.
    elapsed :: Millis
  , -- | In order of arrival.
    seats :: [Seat]
  , host :: PlayerId
  , -- | How many players the current match started with.
    contenders :: Int
  , chatLog :: Seq ChatLine
  , rng :: Rng
  , -- | Source of ids for bots and chat lines.
    lastSerial :: Int
  }

data Phase = Lobby | Countdown Millis | Playing | Finished (Maybe Text)
  deriving stock (Eq, Show)

data Seat = Seat
  { ident :: PlayerId
  , name :: Text
  , control :: Control
  , stage :: Stage
  , wins :: Int
  , -- | Counts batches of effects, so clients can tell new ones from old.
    fxSerial :: Int
  , fx :: [Fx]
  }

data Control = Human | Bot Difficulty Mind

-- | A bot's train of thought.
data Mind = Mind
  { todo :: [Action]
  , -- | The value of 'drawn' the actions were planned for.
    plannedFor :: Int
  , charge :: Millis
  }

data Stage
  = Watching
  | Ready
  | InPlay Game
  | -- | With the match time at which the game ended.
    Done Result Millis Game

data Result = Won | Lost
  deriving stock (Eq, Show)

data ChatLine = ChatLine
  { serial :: Int
  , -- | 'Nothing' for announcements by the room itself.
    sender :: Maybe Text
  , text :: Text
  }
  deriving stock (Eq, Show)

data Refusal
  = RoomFull
  | DuplicateName
  | NotHost
  | MatchInProgress
  | NoPlayers
  | TooManyBots
  deriving stock (Eq, Show)

-- | News for the outside world.
data Signal
  = -- | The room looks different now.
    Changed
  | -- | What the lobby shows about the room is different now.
    Relisted
  | Said ChatLine
  | Evicted PlayerId Text
  deriving stock (Eq, Show)

type Act = ExceptT Refusal (RWS () [Signal] Room)

perform :: Act () -> Room -> (Either Refusal (), Room, [Signal])
perform command = runRWS (runExceptT command) ()

-- | Why a room would refuse a command, if it would.
refusal :: Act () -> Room -> Maybe Refusal
refusal command room = case perform command room of
  (Left reason, _, _) -> Just reason
  _ -> Nothing

newRoom :: Text -> Word32 -> Room
newRoom name seed =
  Room
    { name
    , options = defaultOptions
    , phase = Lobby
    , elapsed = 0
    , seats = []
    , host = PlayerId ""
    , contenders = 0
    , chatLog = Seq.empty
    , rng = fromSeed seed
    , lastSerial = 0
    }

-- * Limits

tickLength, countdownStep, countdownLength :: Millis
tickLength = 50
countdownStep = 800
countdownLength = 3 * countdownStep

maxSeats, maxBots, maxChatLines, maxChatLength :: Int
maxSeats = 12
maxBots = 7
maxChatLines = 50
maxChatLength = 140

-- * Reading a room

humans :: Room -> [PlayerId]
humans room = [seat.ident | seat@Seat {control = Human} <- room.seats]

-- | A room without humans is over, whatever its bots are up to.
deserted :: Room -> Bool
deserted = null . humans

-- | Whether time matters to the room at the moment.
running :: Room -> Bool
running room = case room.phase of
  Countdown _ -> True
  Playing -> True
  _ -> False

-- | Height of the boards in the next match, or in the current one.
shownRows :: Room -> Int
shownRows room = visibleRowsFor room.options players
  where
    players
      | running room = room.contenders
      | otherwise = length (participants room)

participants :: Room -> [Seat]
participants room = filter (not . isWatching) room.seats

isWatching :: Seat -> Bool
isWatching seat = case seat.stage of
  Watching -> True
  _ -> False

isBot :: Seat -> Bool
isBot seat = case seat.control of
  Bot _ _ -> True
  Human -> False

-- * Commands

join :: PlayerId -> Text -> Bool -> Act ()
join ident name spectate = do
  room <- get
  when (length room.seats >= maxSeats) $ throwError RoomFull
  when (nameTaken name room) $ throwError DuplicateName
  when (deserted room) $ modify' \r -> r {host = ident}
  let stage = if spectate || running room then Watching else Ready
  addSeat (newSeat ident name Human) {stage}
  announce (name <> " joined the room")

leave :: PlayerId -> Act ()
leave ident = withSeat ident \seat -> do
  removeSeat ident
  announce (seat.name <> " left the room")

kick :: PlayerId -> PlayerId -> Act ()
kick actor target = do
  hostOnly actor
  unless (actor == target) $ withSeat target \seat -> do
    removeSeat target
    if isBot seat
      then announce (seat.name <> " left the room")
      else do
        announce (seat.name <> " was kicked")
        tell [Evicted target "Removed from room by host"]

-- | The options to change; the rest stay as they are.
data OptionsPatch = OptionsPatch
  { mode :: Maybe Mode
  , startLevel :: Maybe Int
  , garbage :: Maybe GarbageStyle
  , targeting :: Maybe Targeting
  , groundResizer :: Maybe Bool
  }
  deriving stock (Eq, Show)

setOptions :: PlayerId -> OptionsPatch -> Act ()
setOptions actor patch = do
  hostOnly actor
  betweenMatches
  modify' \room -> room {options = apply room.options}
  tell [Changed, Relisted]
  where
    apply Options {..} =
      Options
        { mode = fromMaybe mode patch.mode
        , startLevel = maybe startLevel (max 1 . min 20) patch.startLevel
        , garbage = fromMaybe garbage patch.garbage
        , targeting = fromMaybe targeting patch.targeting
        , groundResizer = fromMaybe groundResizer patch.groundResizer
        }

toggleSpectate :: PlayerId -> Act ()
toggleSpectate actor = withSeat actor \seat -> do
  betweenMatches
  modifySeat actor \s -> s {stage = if isWatching seat then Ready else Watching}
  tell [Changed]

addBot :: PlayerId -> Difficulty -> Act ()
addBot actor difficulty = do
  hostOnly actor
  betweenMatches
  room <- get
  when (length room.seats >= maxSeats) $ throwError RoomFull
  when (length (filter isBot room.seats) >= maxBots) $ throwError TooManyBots
  serial <- nextSerial
  let name = freeName room 1
  addSeat (newSeat (PlayerId ("bot-" <> showText serial)) name (Bot difficulty (Mind [] 0 0)))
  announce (name <> " (" <> Text.toLower label <> ") added")
  where
    label = showText difficulty
    freeName room number
      | nameTaken name room = freeName room (number + 1)
      | otherwise = name
      where
        name = "BOT-" <> Text.toUpper (Text.take 3 label) <> "-" <> showText (number :: Int)

-- | Start a match. The seed decides the pieces everybody gets.
start :: Word32 -> PlayerId -> Act ()
start seed actor = do
  hostOnly actor
  room <- get
  unless (running room) do
    let players = length (participants room)
        game = newGame room.options (visibleRowsFor room.options players) (pieces (fromSeed seed))
        deal seat
          | isWatching seat = seat
          | otherwise = seat {stage = InPlay game, control = refreshed seat.control, fx = []}
        refreshed = \case
          Bot difficulty _ -> Bot difficulty (Mind [] 0 0)
          Human -> Human
    when (players == 0) $ throwError NoPlayers
    modify' \r -> r {phase = Countdown countdownLength, elapsed = 0, contenders = players, seats = map deal r.seats}
    tell [Changed, Relisted]

chat :: PlayerId -> Text -> Act ()
chat actor message = withSeat actor \seat ->
  unless (Text.null text) $ say (Just seat.name) text
  where
    text = Text.take maxChatLength (Text.strip message)

move :: PlayerId -> Action -> Act ()
move actor action = do
  playing <- gets \room -> room.phase == Playing
  when playing $ withGame actor \game -> do
    current <- gets (.options)
    forM_ (act current action game) \step -> do
      record actor step
      checkMatchEnd

-- | Let 'tickLength' pass.
tick :: Act ()
tick =
  gets (.phase) >>= \case
    Countdown left
      | left <= tickLength -> do
          modify' \room -> room {phase = Playing}
          tell [Changed, Relisted]
      | otherwise -> do
          modify' \room -> room {phase = Countdown (left - tickLength)}
          when (countdownValue left /= countdownValue (left - tickLength)) $ tell [Changed]
    Playing -> do
      modify' \room -> room {elapsed = room.elapsed + tickLength}
      everyone <- gets \room -> map (.ident) room.seats
      forM_ everyone \ident -> do
        withGame ident \game -> do
          current <- gets (.options)
          record ident (Engine.tick current tickLength game)
        think ident
      checkMatchEnd
      tell [Changed]
    _ -> pure ()
  where
    countdownValue left = (left + countdownStep - 1) `div` countdownStep

-- * Playing

-- | Let a bot act, if it is one and it is time.
think :: PlayerId -> Act ()
think ident = withSeat ident \seat -> case seat of
  Seat {control = Bot difficulty mind, stage = InPlay game} -> do
    let stale = null mind.todo || mind.plannedFor /= game.drawn
        charge = mind.charge + tickLength
        remember m = modifySeat ident \s -> s {control = Bot difficulty m}
    todo <- if stale then state \room -> replan difficulty game room else pure mind.todo
    case todo of
      action : rest | charge >= actionInterval difficulty -> do
        remember Mind {todo = rest, plannedFor = game.drawn, charge = charge - actionInterval difficulty}
        current <- gets (.options)
        forM_ (act current action game) (record ident)
      _ -> remember Mind {todo, plannedFor = game.drawn, charge}
  _ -> pure ()
  where
    replan difficulty game room = (actions, room {rng})
      where
        (actions, rng) = plan difficulty game room.rng

-- | Take note of what a move or a tick led to.
record :: PlayerId -> Step -> Act ()
record ident step = do
  now <- gets (.elapsed)
  modifySeat ident \seat ->
    noteworthy step.fx case step.outcome of
      StillPlaying -> seat {stage = InPlay step.game}
      ToppedOut -> seat {stage = Done Lost now step.game}
      SprintCompleted -> seat {stage = Done Won now step.game, wins = seat.wins + 1}
  when (step.attack > 0) $ route ident step.attack
  tell [Changed]

noteworthy :: [Fx] -> Seat -> Seat
noteworthy [] seat = seat
noteworthy events seat = seat {fx = events, fxSerial = seat.fxSerial + 1}

-- | Send garbage to whoever the room's targeting mode picks.
route :: PlayerId -> Int -> Act ()
route attacker power = do
  room <- get
  let rivals = [(seat.ident, game) | seat@Seat {stage = InPlay game} <- room.seats, seat.ident /= attacker]
  unless (room.options.garbage == Off || null rivals) do
    targets <- case room.options.targeting of
      Everyone -> pure (map fst rivals)
      Random -> do
        n <- roll (length rivals)
        pure (map fst (take 1 (drop n rivals)))
      Leader -> pure (map fst (take 1 (sortOn (Down . (.score) . snd) rivals)))
    forM_ targets \target -> do
      hole <- roll Board.width
      withGame target \game ->
        modifySeat target \seat ->
          seat {stage = InPlay (receive Attack {lines = power, hole, delay = garbageDelay} game)}
  where
    roll n = state \room -> let (value, rng) = below n room.rng in (value, room {rng})

checkMatchEnd :: Act ()
checkMatchEnd = do
  room <- get
  let survivors = [seat.ident | seat@Seat {stage = InPlay _} <- room.seats]
      finished = [(seat, game) | seat@Seat {stage = Done _ _ game} <- room.seats]
      best = take 1 (sortOn (Down . (.score) . snd) finished)
  when (running room) case room.options.mode of
    Sprint
      | Just winner <- find hasWon room.seats -> do
          finish (Just winner.name)
          announce (winner.name <> " cleared 40 lines!")
      | null survivors -> finish Nothing
    Marathon
      | null survivors, room.contenders > 1, [(seat, _)] <- best -> crown "HIGH SCORE!" seat.ident
      | null survivors -> finish Nothing
    Battle
      | room.contenders > 1, [survivor] <- survivors -> do
          crown "VICTORY!" survivor
          withSeat survivor \seat -> announce (seat.name <> " wins the match!")
      | null survivors -> finish Nothing
    _ -> pure ()
  where
    hasWon seat = case seat.stage of
      Done Won _ _ -> True
      _ -> False

    finish winner = do
      modify' \room -> room {phase = Finished winner}
      tell [Changed, Relisted]

    crown title ident = withSeat ident \seat -> do
      now <- gets (.elapsed)
      let stage = case seat.stage of
            InPlay game -> Done Won now game
            Done _ at game -> Done Won at game
            other -> other
      modifySeat ident \s -> noteworthy [Victory title] s {stage, wins = s.wins + 1}
      finish (Just seat.name)

-- * Helpers

hostOnly :: PlayerId -> Act ()
hostOnly actor = do
  allowed <- gets \room -> room.host == actor
  unless allowed $ throwError NotHost

betweenMatches :: Act ()
betweenMatches = do
  busy <- gets running
  when busy $ throwError MatchInProgress

newSeat :: PlayerId -> Text -> Control -> Seat
newSeat ident name control = Seat {ident, name, control, stage = Ready, wins = 0, fxSerial = 0, fx = []}

nameTaken :: Text -> Room -> Bool
nameTaken wanted room = any (\seat -> Text.toLower seat.name == Text.toLower wanted) room.seats

addSeat :: Seat -> Act ()
addSeat seat = do
  modify' \room -> room {seats = room.seats ++ [seat]}
  tell [Changed, Relisted]

-- | Free a seat, passing on the host role and ending the match if need be.
removeSeat :: PlayerId -> Act ()
removeSeat ident = do
  wasHost <- gets \room -> room.host == ident
  modify' \room -> room {seats = filter ((/= ident) . (.ident)) room.seats}
  heir <- gets \room -> find (not . isBot) room.seats
  forM_ heir \seat -> when wasHost do
    modify' \room -> room {host = seat.ident}
    announce (seat.name <> " is now room host")
  checkMatchEnd
  tell [Changed, Relisted]

withSeat :: PlayerId -> (Seat -> Act ()) -> Act ()
withSeat ident use = gets (find ((== ident) . (.ident)) . (.seats)) >>= mapM_ use

withGame :: PlayerId -> (Game -> Act ()) -> Act ()
withGame ident use = withSeat ident \seat -> case seat.stage of
  InPlay game -> use game
  _ -> pure ()

modifySeat :: PlayerId -> (Seat -> Seat) -> Act ()
modifySeat ident change = modify' \room ->
  room {seats = [if seat.ident == ident then change seat else seat | seat <- room.seats]}

announce :: Text -> Act ()
announce = say Nothing

say :: Maybe Text -> Text -> Act ()
say sender text = do
  serial <- nextSerial
  let line = ChatLine {serial, sender, text}
  modify' \room -> room {chatLog = Seq.drop (length room.chatLog + 1 - maxChatLines) (room.chatLog |> line)}
  tell [Said line]

nextSerial :: Act Int
nextSerial = state \room -> let serial = room.lastSerial + 1 in (serial, room {lastSerial = serial})

showText :: Show a => a -> Text
showText = Text.pack . show
