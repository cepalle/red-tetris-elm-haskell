-- | The rules of a single player's game, as pure functions.
--
-- The engine knows nothing about rooms, names or networking: a move or a tick
-- takes a 'Game' and returns a 'Step' describing everything that came of it.
module RedTetris.Engine
  ( Action (..)
  , Attack (..)
  , Clear (..)
  , Fx (..)
  , Game (..)
  , Outcome (..)
  , Step (..)
  , act
  , enter
  , newGame
  , receive
  , tick
  , turned
  ) where

import Data.List (find)
import Data.Text (Text)
import RedTetris.Board (Board, GarbageRow (..))
import RedTetris.Board qualified as Board
import RedTetris.Piece (Piece, Placement (..), Turn, kicks, shift, spawnAt, turnFacing)
import RedTetris.Rng (Stream (..))
import RedTetris.Rules
import RedTetris.Scoring (Award (..), Lock (..), Spin (..), award, detectSpin)

data Action = MoveLeft | MoveRight | SoftDrop | HardDrop | Rotate Turn | Hold
  deriving stock (Eq, Show)

-- | Garbage on its way to a player.
data Attack = Attack
  { lines :: Int
  , hole :: Int
  , -- | Time left before it may land.
    delay :: Millis
  }
  deriving stock (Eq, Show)

data Game = Game
  { board :: Board
  , active :: Maybe Placement
  , upcoming :: Stream Piece
  , -- | Pieces taken from the sequence so far.
    drawn :: Int
  , held :: Maybe Piece
  , canHold :: Bool
  , incoming :: [Attack]
  , score :: Int
  , level :: Int
  , lines :: Int
  , -- | Line-clearing locks in a row, minus one; -1 when there is no streak.
    combo :: Int
  , backToBack :: Bool
  , placed :: Int
  , sent :: Int
  , gravityClock :: Millis
  , -- | Time spent on the ground; always 0 while the piece can still fall.
    lockClock :: Millis
  , lockResets :: Int
  , -- | Index of the wall kick used, if the last move was a rotation.
    lastKick :: Maybe Int
  }

data Clear = Clear
  { label :: Text
  , spin :: Spin
  , -- | Cleared rows, as indices into the whole board.
    rows :: [Int]
  , combo :: Int
  , backToBack :: Bool
  , perfect :: Bool
  , attack :: Int
  }
  deriving stock (Eq, Show)

-- | Noteworthy moments, for the client to dramatise.
data Fx
  = Cleared Clear
  | HardDropped
  | GarbageLanded Int
  | LevelUp Int
  | KnockedOut Text
  | Victory Text
  deriving stock (Eq, Show)

data Outcome = StillPlaying | ToppedOut | SprintCompleted
  deriving stock (Eq, Show)

data Step = Step
  { game :: Game
  , -- | Garbage lines sent to opponents, after cancelling incoming ones.
    attack :: Int
  , fx :: [Fx]
  , outcome :: Outcome
  }

quietly :: Game -> Step
quietly game = Step {game, attack = 0, fx = [], outcome = StillPlaying}

-- | A fresh game with its first piece in play.
newGame :: Options -> Int -> Stream Piece -> Game
newGame options shownRows (first :> rest) =
  Game
    { board
    , active = enter board first
    , upcoming = rest
    , drawn = 1
    , held = Nothing
    , canHold = True
    , incoming = []
    , score = 0
    , level = options.startLevel
    , lines = 0
    , combo = -1
    , backToBack = False
    , placed = 0
    , sent = 0
    , gravityClock = 0
    , lockClock = 0
    , lockResets = 0
    , lastKick = Nothing
    }
  where
    board = Board.empty shownRows

-- | Where a new piece appears, one row higher than usual if need be. 'Nothing'
-- means there is no room left for it.
enter :: Board -> Piece -> Maybe Placement
enter board piece = find (Board.fits board) [spawn, shift 0 (-1) spawn]
  where
    spawn = spawnAt Board.hiddenRows piece

-- | Bring a piece into play, or end the game if it doesn't fit.
deploy :: Piece -> Game -> Step
deploy piece game = case enter game.board piece of
  Just at -> quietly fresh {active = Just at}
  Nothing -> Step {game = fresh {active = Nothing}, attack = 0, fx = [KnockedOut "BLOCK OUT"], outcome = ToppedOut}
  where
    fresh = game {gravityClock = 0, lockClock = 0, lockResets = 0, lastKick = Nothing}

deployNext :: Game -> Step
deployNext game = deploy piece game {upcoming = rest, drawn = game.drawn + 1}
  where
    piece :> rest = game.upcoming

receive :: Attack -> Game -> Game
receive attack game = game {incoming = game.incoming ++ [attack]}

-- | Apply a player's action. 'Nothing' means it had no effect.
act :: Options -> Action -> Game -> Maybe Step
act options action game = do
  at <- game.active
  case action of
    MoveLeft -> quietly <$> slide (-1) at game
    MoveRight -> quietly <$> slide 1 at game
    SoftDrop -> quietly <$> softDrop at game
    HardDrop -> Just (hardDrop options at game)
    Rotate turn -> quietly <$> rotate turn at game
    Hold -> hold at.piece game

slide :: Int -> Placement -> Game -> Maybe Game
slide dx at game
  | Board.fits game.board moved = Just (settle at moved game {lastKick = Nothing})
  | otherwise = Nothing
  where
    moved = shift dx 0 at

softDrop :: Placement -> Game -> Maybe Game
softDrop at game
  | resting game.board at = Nothing
  | otherwise =
      Just game {active = Just (shift 0 1 at), score = game.score + 1, gravityClock = 0, lastKick = Nothing}

hardDrop :: Options -> Placement -> Game -> Step
hardDrop options at game = lock options Dropped target game {score = game.score + 2 * (target.y - at.y)}
  where
    target = Board.landing game.board at

-- | The placement reached by turning a piece, with the index of the wall kick
-- that made it fit.
turned :: Board -> Turn -> Placement -> Maybe (Int, Placement)
turned board turn at = find (Board.fits board . snd) (zip [0 ..] (map kicked (kicks at.piece at.facing turn)))
  where
    kicked (dx, dy) = (shift dx dy at) {facing = turnFacing turn at.facing}

rotate :: Turn -> Placement -> Game -> Maybe Game
rotate turn at game = do
  (kick, moved) <- turned game.board turn at
  Just (settle at moved game {lastKick = Just kick})

hold :: Piece -> Game -> Maybe Step
hold piece game
  | game.canHold = Just (maybe deployNext deploy game.held stowed)
  | otherwise = Nothing
  where
    stowed = game {held = Just piece, canHold = False}

resting :: Board -> Placement -> Bool
resting board = not . Board.fits board . shift 0 1

-- | Commit a sideways or rotating move. Moving a piece that is already on the
-- ground restarts its lock delay, a limited number of times.
settle :: Placement -> Placement -> Game -> Game
settle from to game
  | not (resting game.board to) = moved {lockClock = 0}
  | resting game.board from && game.lockResets < maxLockResets =
      moved {lockClock = 0, lockResets = game.lockResets + 1}
  | otherwise = moved
  where
    moved = game {active = Just to}

-- | Let time pass: attacks get closer, and the piece falls or locks.
tick :: Options -> Millis -> Game -> Step
tick options elapsed game = case game.active of
  Nothing -> quietly game
  Just at
    | not (resting game.board at) -> quietly (fall elapsed at waited)
    | game.lockClock + elapsed >= lockDelay -> lock options Settled at waited
    | otherwise -> quietly waited {lockClock = game.lockClock + elapsed}
  where
    waited = game {incoming = [a {delay = max 0 (a.delay - elapsed)} | a <- game.incoming]}

fall :: Millis -> Placement -> Game -> Game
fall elapsed start game = go start (game.gravityClock + elapsed)
  where
    interval = gravityInterval game.level
    go at clock
      | resting game.board at = arrive at 0
      | clock >= interval = go (shift 0 1 at) (clock - interval)
      | otherwise = arrive at clock
    arrive at clock =
      game {active = Just at, gravityClock = clock, lastKick = if at == start then game.lastKick else Nothing}

-- | How a piece came to lock.
data Landing = Dropped | Settled
  deriving stock (Eq)

-- | Fix the piece in place and deal with every consequence of that.
lock :: Options -> Landing -> Placement -> Game -> Step
lock options how at game
  | Board.onlyHidden at =
      Step {game = game {board = stamped, active = Nothing}, attack = 0, fx = [KnockedOut "TOP OUT"], outcome = ToppedOut}
  | options.mode == Sprint && settled.lines >= sprintGoal = ended SprintCompleted (Victory "40L COMPLETE!")
  | buried = ended ToppedOut (KnockedOut "TOP OUT")
  | otherwise = let next = deployNext settled {canHold = True} in next {attack = outgoing, fx = fx ++ next.fx}
  where
    stamped = Board.stamp at game.board
    (cleared, fullRows) = Board.clearFullRows stamped
    count = length fullRows
    spin = detectSpin game.board game.lastKick at
    combo = if count > 0 then game.combo + 1 else -1
    perfect = count > 0 && Board.isClean cleared
    prize =
      award
        Lock
          { cleared = count
          , spin
          , level = game.level
          , combo = max 0 combo
          , backToBack = game.backToBack
          , perfect
          }

    (pending, outgoing) = cancel prize.attack game.incoming
    -- Clearing a line holds garbage back for another piece.
    (board, buried, incoming, landed)
      | count > 0 = (cleared, False, pending, 0)
      | otherwise = land options.garbage pending cleared

    level
      | options.mode == Sprint = game.level
      | otherwise = levelFor options (game.lines + count)

    settled =
      game
        { board
        , active = Nothing
        , incoming
        , score = game.score + prize.points
        , level
        , lines = game.lines + count
        , combo
        , backToBack = prize.backToBack
        , placed = game.placed + 1
        , sent = game.sent + outgoing
        }

    fx =
      concat
        [ [LevelUp level | level > game.level]
        , [HardDropped | how == Dropped, count == 0, spin == NoSpin]
        , [Cleared clear | count > 0 || spin /= NoSpin]
        , [GarbageLanded landed | landed > 0]
        ]
    clear =
      Clear
        { label = prize.label
        , spin
        , rows = fullRows
        , combo = max 0 combo
        , backToBack = count > 0 && game.backToBack && prize.backToBack
        , perfect
        , attack = prize.attack
        }

    ended outcome finale = Step {game = settled, attack = outgoing, fx = fx ++ [finale], outcome}

-- | Spend an attack on cancelling incoming garbage, oldest first. Returns what
-- is still incoming and what is left of the attack.
cancel :: Int -> [Attack] -> ([Attack], Int)
cancel power = \case
  a : rest
    | power >= a.lines -> cancel (power - a.lines) rest
    | power > 0 -> (weaken power a : rest, 0)
  pending -> (pending, power)

weaken :: Int -> Attack -> Attack
weaken n a = Attack {lines = a.lines - n, hole = a.hole, delay = a.delay}

-- | Let the garbage whose delay has run out land, up to the per-drop limit.
-- Returns the new board, whether it overflowed, what is still waiting, and how
-- many rows landed.
land :: GarbageStyle -> [Attack] -> Board -> (Board, Bool, [Attack], Int)
land style pending board0 = case style of
  Off -> (board0, False, pending, 0)
  Holes -> foldl' (arrive WithHole) (board0, False, [], 0) pending
  Indestructible -> foldl' (arrive (const SolidSteel)) (board0, False, [], 0) pending
  where
    arrive rowKind (board, buried, waiting, landed) a
      | a.delay > 0 || n == 0 = (board, buried, waiting ++ [a], landed)
      | otherwise = (raised, buried || overflowed, waiting ++ [weaken n a | n < a.lines], landed + n)
      where
        n = min a.lines (maxGarbagePerDrop - landed)
        (raised, overflowed) = Board.pushUp n (rowKind a.hole) board
