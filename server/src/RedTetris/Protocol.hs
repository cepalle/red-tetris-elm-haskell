-- | The JSON messages exchanged with clients.
--
-- Everything a client sends is decoded into a closed type here, so nothing
-- malformed gets any further.
module RedTetris.Protocol
  ( ClientMessage (..)
  , ServerMessage (..)
  , Summary (..)
  , parseName
  , summarise
  ) where

import Data.Aeson hiding (Options)
import Data.Aeson.Types (Pair, Parser)
import Data.Char (isAscii, isAlphaNum)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as Text
import RedTetris.Board (Cell (..))
import RedTetris.Board qualified as Board
import RedTetris.Bot (Difficulty (..))
import RedTetris.Engine (Action (..), Attack (..), Clear (..), Fx (..), Game (..))
import RedTetris.Piece (Piece, Placement (..), Turn (..), cellsOf)
import RedTetris.Rng (prefix)
import RedTetris.Room hiding (chat)
import RedTetris.Rules
import RedTetris.Scoring (Spin (..))

-- * From clients

data ClientMessage
  = Join {room :: Text, player :: Text, spectate :: Bool}
  | Leave
  | SetOptions OptionsPatch
  | ToggleSpectate
  | AddBot Difficulty
  | Kick PlayerId
  | Start
  | Move Action
  | Chat Text
  deriving stock (Eq, Show)

instance FromJSON ClientMessage where
  parseJSON = withObject "message" \o ->
    (o .: "type" :: Parser Text) >>= \case
      "join" -> do
        room <- o .: "room" >>= parseName
        player <- o .: "player" >>= parseName
        spectate <- o .:? "spectate" .!= False
        pure Join {room, player, spectate}
      "leave" -> pure Leave
      "options" ->
        SetOptions
          <$> ( OptionsPatch
                  <$> (o .:? "mode" >>= traverse (oneOf modeName))
                  <*> o .:? "startLevel"
                  <*> (o .:? "garbage" >>= traverse (oneOf garbageName))
                  <*> (o .:? "targeting" >>= traverse (oneOf targetingName))
                  <*> o .:? "groundResizer"
              )
      "toggleSpectate" -> pure ToggleSpectate
      "addBot" -> AddBot <$> (o .: "difficulty" >>= oneOf difficultyName)
      "kick" -> Kick . PlayerId <$> o .: "id"
      "start" -> pure Start
      "move" -> Move <$> (o .: "action" >>= parseAction)
      "chat" -> Chat <$> o .: "text"
      other -> fail ("unknown message type " <> show other)

-- | Room and player names: 2-16 letters, digits, underscores or dashes.
parseName :: MonadFail m => Text -> m Text
parseName raw
  | valid = pure trimmed
  | otherwise = fail "Room and player names must be 2-16 characters (letters, numbers, _ or -)."
  where
    trimmed = Text.strip raw
    valid = Text.all allowed trimmed && Text.length trimmed >= 2 && Text.length trimmed <= 16
    allowed c = isAscii c && isAlphaNum c || c == '_' || c == '-'

parseAction :: Text -> Parser Action
parseAction = \case
  "left" -> pure MoveLeft
  "right" -> pure MoveRight
  "down" -> pure SoftDrop
  "drop" -> pure HardDrop
  "cw" -> pure (Rotate Clockwise)
  "ccw" -> pure (Rotate CounterClockwise)
  "180" -> pure (Rotate HalfTurn)
  "hold" -> pure Hold
  other -> fail ("unknown action " <> show other)

-- | Decode an enumeration given the names of its values.
oneOf :: (Enum a, Bounded a) => (a -> Text) -> Text -> Parser a
oneOf nameOf text = case [value | value <- [minBound ..], nameOf value == text] of
  value : _ -> pure value
  [] -> fail ("unexpected value " <> show text)

modeName :: Mode -> Text
modeName = \case
  Battle -> "battle"
  Marathon -> "marathon"
  Sprint -> "sprint"

garbageName :: GarbageStyle -> Text
garbageName = \case
  Holes -> "holes"
  Indestructible -> "indestructible"
  Off -> "off"

targetingName :: Targeting -> Text
targetingName = \case
  Everyone -> "all"
  Random -> "random"
  Leader -> "leader"

difficultyName :: Difficulty -> Text
difficultyName = \case
  Easy -> "easy"
  Medium -> "medium"
  Hard -> "hard"
  Master -> "master"

-- * To clients

data ServerMessage
  = -- | The first message on every connection.
    Welcome PlayerId
  | Rooms [Summary]
  | -- | You are in this room, and this is what was said before you came.
    Joined Text [ChatLine]
  | State Room
  | ChatSaid ChatLine
  | -- | You are back in the lobby, with a reason if it wasn't your idea.
    BackToLobby (Maybe Text)
  | Refused Refusal
  | Malformed Text

data Summary = Summary
  { name :: Text
  , phase :: Text
  , mode :: Mode
  , humans :: Int
  , players :: [Text]
  }
  deriving stock (Eq, Show)

summarise :: Room -> Summary
summarise room =
  Summary
    { name = room.name
    , phase = phaseName room.phase
    , mode = room.options.mode
    , humans = length (RedTetris.Room.humans room)
    , players = map (.name) room.seats
    }

instance ToJSON ServerMessage where
  toJSON = \case
    Welcome (PlayerId ident) -> message "welcome" ["id" .= ident]
    Rooms summaries -> message "rooms" ["rooms" .= map summaryJson summaries]
    Joined room chat -> message "joined" ["room" .= room, "chat" .= map chatJson chat]
    State room -> message "state" (roomPairs room)
    ChatSaid line -> message "chat" ["line" .= chatJson line]
    BackToLobby reason -> message "left" ["reason" .= reason]
    Refused reason -> let (code, text) = explain reason in failure code text
    Malformed text -> failure "BAD_MESSAGE" text
    where
      failure :: Text -> Text -> Value
      failure code text = message "error" ["code" .= code, "message" .= text]

message :: Text -> [Pair] -> Value
message kind fields = object ("type" .= kind : fields)

explain :: Refusal -> (Text, Text)
explain = \case
  RoomFull -> ("ROOM_FULL", "Room is full")
  DuplicateName -> ("DUPLICATE_NAME", "A player with this name is already in the room")
  NotHost -> ("NOT_HOST", "Only the room host can do that")
  MatchInProgress -> ("MATCH_IN_PROGRESS", "Wait for the current game to finish")
  NoPlayers -> ("NO_PLAYERS", "At least one active player is required")
  TooManyBots -> ("TOO_MANY_BOTS", "Bot limit reached")

summaryJson :: Summary -> Value
summaryJson summary =
  object
    [ "name" .= summary.name
    , "phase" .= summary.phase
    , "mode" .= modeName summary.mode
    , "humans" .= summary.humans
    , "players" .= summary.players
    ]

chatJson :: ChatLine -> Value
chatJson line = object ["id" .= line.serial, "sender" .= line.sender, "text" .= line.text]

phaseName :: Phase -> Text
phaseName = \case
  Lobby -> "lobby"
  Countdown _ -> "countdown"
  Playing -> "playing"
  Finished _ -> "finished"

roomPairs :: Room -> [Pair]
roomPairs room =
  [ "name" .= room.name
  , "phase" .= phaseName room.phase
  , "countdown" .= case room.phase of
      Countdown left -> (left + countdownStep - 1) `div` countdownStep
      _ -> 0
  , "winner" .= case room.phase of
      Finished winner -> winner
      _ -> Nothing
  , "elapsed" .= room.elapsed
  , "rows" .= shownRows room
  , "options" .= optionsJson room.options
  , "players" .= map (seatJson room) room.seats
  ]

optionsJson :: Options -> Value
optionsJson options =
  object
    [ "mode" .= modeName options.mode
    , "startLevel" .= options.startLevel
    , "garbage" .= garbageName options.garbage
    , "targeting" .= targetingName options.targeting
    , "groundResizer" .= options.groundResizer
    ]

seatJson :: Room -> Seat -> Value
seatJson room seat =
  object
    [ "id" .= ident
    , "name" .= seat.name
    , "host" .= (room.host == seat.ident)
    , "bot" .= case seat.control of
        Bot difficulty _ -> Just (difficultyName difficulty)
        Human -> Nothing
    , "status" .= status
    , "wins" .= seat.wins
    , "fx" .= object ["serial" .= seat.fxSerial, "events" .= map fxJson seat.fx]
    , "game" .= game
    ]
  where
    PlayerId ident = seat.ident
    (status, game) = case seat.stage of
      Watching -> ("spectator" :: Text, Nothing)
      Ready -> ("ready", Nothing)
      InPlay g -> ("playing", Just (gameJson room.elapsed Nothing g))
      Done Won at g -> ("won", Just (gameJson at (Just at) g))
      Done Lost at g -> ("lost", Just (gameJson at (Just at) g))

-- | A game as clients draw it: only visible rows, and coordinates relative to
-- them.
gameJson :: Millis -> Maybe Millis -> Game -> Value
gameJson played finishedAt game =
  object
    [ "board" .= map row (Board.visible game.board)
    , "piece" .= fmap (pieceLetter . (.piece)) active
    , "cells" .= foldMap onScreen active
    , "ghost" .= foldMap (onScreen . Board.landing game.board) active
    , "hold" .= fmap pieceLetter game.held
    , "canHold" .= game.canHold
    , "next" .= Text.pack (map pieceLetter (prefix previewLength game.upcoming))
    , "incoming" .= [object ["lines" .= a.lines, "delay" .= a.delay] | a <- game.incoming]
    , "score" .= game.score
    , "level" .= game.level
    , "lines" .= game.lines
    , "combo" .= max 0 game.combo
    , "backToBack" .= game.backToBack
    , "piecesPerSecond" .= rounded 2 (fromIntegral game.placed / seconds)
    , "attackPerMinute" .= rounded 1 (fromIntegral game.sent * 60 / seconds)
    , "spectrum" .= Board.spectrum game.board
    , "finishedAt" .= finishedAt
    ]
  where
    -- Once the game is over, only the stack is left.
    active = if isNothing finishedAt then game.active else Nothing
    seconds = max 0.5 (fromIntegral played / 1000)

-- | Coordinates of the visible squares of a placement.
onScreen :: Placement -> [(Int, Int)]
onScreen at = [(x, y - Board.hiddenRows) | (x, y) <- cellsOf at, y >= Board.hiddenRows]

rounded :: Int -> Double -> Double
rounded digits value = fromIntegral (round (value * scale) :: Int) / scale
  where
    scale = 10 ^ digits

-- | One character per square: the piece's letter, @G@arbage, @X@ for steel, or
-- a dot.
row :: [Cell] -> Text
row = Text.pack . map \case
  Empty -> '.'
  Filled piece -> pieceLetter piece
  Garbage -> 'G'
  Steel -> 'X'

pieceLetter :: Piece -> Char
pieceLetter piece = case show piece of
  letter : _ -> letter
  [] -> '?'

fxJson :: Fx -> Value
fxJson = \case
  Cleared clear ->
    message
      "clear"
      [ "label" .= clear.label
      , "style" .= style clear
      , "rows" .= [y - Board.hiddenRows | y <- clear.rows, y >= Board.hiddenRows]
      , "lines" .= length clear.rows
      , "combo" .= clear.combo
      , "backToBack" .= clear.backToBack
      , "attack" .= clear.attack
      ]
  HardDropped -> message "hardDrop" []
  GarbageLanded count -> message "garbage" ["lines" .= count]
  LevelUp level -> message "levelUp" ["level" .= level]
  KnockedOut label -> message "knockout" ["label" .= label]
  Victory label -> message "victory" ["label" .= label]
  where
    style :: Clear -> Text
    style clear
      | clear.perfect = "perfect"
      | clear.spin /= NoSpin = "spin"
      | length clear.rows >= 4 = "tetris"
      | otherwise = "plain"
