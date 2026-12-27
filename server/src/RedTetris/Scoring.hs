-- | Points and attack power awarded for locking a piece.
module RedTetris.Scoring
  ( Award (..)
  , Lock (..)
  , Spin (..)
  , award
  , detectSpin
  ) where

import Data.Text (Text)
import RedTetris.Board (Board, solidAt)
import RedTetris.Piece (Facing (..), Piece (T), Placement (..))

data Spin = NoSpin | Mini | Full
  deriving stock (Eq, Show)

-- | Three-corner T-spin detection. The second argument is the index of the
-- wall kick that got the piece there, if its last move was a rotation.
detectSpin :: Board -> Maybe Int -> Placement -> Spin
detectSpin board lastKick at = case lastKick of
  Just kick | at.piece == T && cornersFilled >= 3 -> if frontFilled || kick == 4 then Full else Mini
  _ -> NoSpin
  where
    corner dx dy = solidAt board (at.x + 1 + dx, at.y + 1 + dy)
    (topLeft, topRight) = (corner (-1) (-1), corner 1 (-1))
    (bottomLeft, bottomRight) = (corner (-1) 1, corner 1 1)
    cornersFilled = length (filter id [topLeft, topRight, bottomLeft, bottomRight])
    frontFilled = case at.facing of
      Spawn -> topLeft && topRight
      East -> topRight && bottomRight
      South -> bottomLeft && bottomRight
      West -> topLeft && bottomLeft

-- | What happened when a piece locked.
data Lock = Lock
  { cleared :: Int
  , spin :: Spin
  , level :: Int
  , -- | Line-clearing locks in a row before this one; 0 for the first.
    combo :: Int
  , backToBack :: Bool
  , perfect :: Bool
  }
  deriving stock (Eq, Show)

data Award = Award
  { points :: Int
  , attack :: Int
  , backToBack :: Bool
  , label :: Text
  }
  deriving stock (Eq, Show)

award :: Lock -> Award
award lock
  | lock.cleared == 0 = Award (basePoints * lock.level) 0 lock.backToBack name
  | otherwise =
      Award
        { points = streakPoints + 50 * lock.combo * lock.level + (if lock.perfect then 3000 * lock.level else 0)
        , attack = baseAttack + (if streak then 1 else 0) + comboAttack lock.combo + (if lock.perfect then 6 else 0)
        , backToBack = difficult
        , label = if lock.perfect then "PERFECT CLEAR" else name
        }
  where
    (name, basePoints, baseAttack) = base lock.spin lock.cleared
    difficult = lock.spin /= NoSpin || lock.cleared >= 4
    streak = lock.backToBack && difficult
    -- Base points are multiples of 200 for difficult clears, so x1.5 is exact.
    streakPoints
      | streak = basePoints * lock.level * 3 `div` 2
      | otherwise = basePoints * lock.level

comboAttack :: Int -> Int
comboAttack combo
  | combo >= 7 = 4
  | combo >= 5 = 3
  | combo >= 3 = 2
  | combo >= 1 = 1
  | otherwise = 0

-- | Name, points and attack of a lock before any bonus.
base :: Spin -> Int -> (Text, Int, Int)
base Full = \case
  0 -> ("T-SPIN", 400, 0)
  1 -> ("T-SPIN SINGLE", 800, 2)
  2 -> ("T-SPIN DOUBLE", 1200, 4)
  _ -> ("T-SPIN TRIPLE", 1600, 6)
base Mini = \case
  0 -> ("T-SPIN MINI", 100, 0)
  1 -> ("T-SPIN MINI SINGLE", 200, 0)
  _ -> ("T-SPIN MINI DOUBLE", 400, 1)
base NoSpin = \case
  0 -> ("", 0, 0)
  1 -> ("SINGLE", 100, 0)
  2 -> ("DOUBLE", 300, 1)
  3 -> ("TRIPLE", 500, 2)
  _ -> ("TETRIS", 800, 4)
