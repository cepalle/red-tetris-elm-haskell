-- | Match options and the tunable numbers of the game.
module RedTetris.Rules
  ( GarbageStyle (..)
  , Millis
  , Mode (..)
  , Options (..)
  , Targeting (..)
  , defaultOptions
  , garbageDelay
  , gravityInterval
  , levelFor
  , lockDelay
  , maxGarbagePerDrop
  , maxLockResets
  , previewLength
  , sprintGoal
  , visibleRowsFor
  ) where

type Millis = Int

data Mode = Battle | Marathon | Sprint
  deriving stock (Eq, Show, Enum, Bounded)

data GarbageStyle = Holes | Indestructible | Off
  deriving stock (Eq, Show, Enum, Bounded)

data Targeting = Everyone | Random | Leader
  deriving stock (Eq, Show, Enum, Bounded)

data Options = Options
  { mode :: Mode
  , startLevel :: Int
  , garbage :: GarbageStyle
  , targeting :: Targeting
  , groundResizer :: Bool
  }
  deriving stock (Eq, Show)

defaultOptions :: Options
defaultOptions =
  Options
    { mode = Battle
    , startLevel = 1
    , garbage = Holes
    , targeting = Everyone
    , groundResizer = False
    }

-- | How long a grounded piece may still be moved.
lockDelay :: Millis
lockDelay = 500

-- | How many moves may restart the lock delay of one piece.
maxLockResets :: Int
maxLockResets = 15

-- | How long an attack is announced before it can land.
garbageDelay :: Millis
garbageDelay = 500

maxGarbagePerDrop :: Int
maxGarbagePerDrop = 8

sprintGoal :: Int
sprintGoal = 40

previewLength :: Int
previewLength = 5

-- | Boards grow by two rows per extra player when the ground resizer is on.
visibleRowsFor :: Options -> Int -> Int
visibleRowsFor options players
  | options.groundResizer = 20 + min 8 (2 * max 0 (players - 1))
  | otherwise = 20

levelFor :: Options -> Int -> Int
levelFor options clearedLines = max 1 options.startLevel + clearedLines `div` 10

-- | Time a piece takes to fall one row.
gravityInterval :: Int -> Millis
gravityInterval level = case drop (level - 1) table of
  interval : _ -> interval
  [] -> 20
  where
    table = [750, 640, 540, 450, 370, 300, 240, 190, 150, 120, 95, 75, 60, 50, 45, 38, 32, 27, 23]
