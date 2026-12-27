-- | Tetrominoes and the Super Rotation System.
--
-- Only the seven spawn shapes and the published SRS offset data are written
-- down; every rotated shape and every quarter-turn wall kick is derived.
module RedTetris.Piece
  ( Piece (..)
  , Facing (..)
  , Turn (..)
  , Placement (..)
  , allPieces
  , boxSize
  , cellsOf
  , kicks
  , shift
  , spawnAt
  , turnFacing
  ) where

import Data.Vector qualified as V

data Piece = I | J | L | O | S | T | Z
  deriving stock (Eq, Ord, Show, Read, Enum, Bounded)

-- | The orientation of a piece, in clockwise order from spawn.
data Facing = Spawn | East | South | West
  deriving stock (Eq, Ord, Show, Enum, Bounded)

data Turn = Clockwise | CounterClockwise | HalfTurn
  deriving stock (Eq, Show, Enum, Bounded)

-- | A piece on the board. @(x, y)@ is the top-left corner of its bounding box,
-- with @y@ growing downwards.
data Placement = Placement
  { piece :: Piece
  , facing :: Facing
  , x :: Int
  , y :: Int
  }
  deriving stock (Eq, Show)

allPieces :: [Piece]
allPieces = [minBound .. maxBound]

-- | Side of the square a piece rotates in.
boxSize :: Piece -> Int
boxSize = \case
  I -> 4
  O -> 4
  _ -> 3

spawnShape :: Piece -> [(Int, Int)]
spawnShape = \case
  I -> [(0, 1), (1, 1), (2, 1), (3, 1)]
  J -> [(0, 0), (0, 1), (1, 1), (2, 1)]
  L -> [(2, 0), (0, 1), (1, 1), (2, 1)]
  O -> [(1, 0), (2, 0), (1, 1), (2, 1)]
  S -> [(1, 0), (2, 0), (0, 1), (1, 1)]
  T -> [(1, 0), (0, 1), (1, 1), (2, 1)]
  Z -> [(0, 0), (1, 0), (1, 1), (2, 1)]

-- | All 28 shapes, computed once.
shapes :: V.Vector (V.Vector [(Int, Int)])
shapes = V.fromList [V.fromList (take 4 (iterate (quarter p) (spawnShape p))) | p <- allPieces]
  where
    quarter O = id
    quarter p = map \(cx, cy) -> (boxSize p - 1 - cy, cx)

-- | The four board squares a placement occupies.
cellsOf :: Placement -> [(Int, Int)]
cellsOf at = [(at.x + cx, at.y + cy) | (cx, cy) <- shapes V.! fromEnum at.piece V.! fromEnum at.facing]

shift :: Int -> Int -> Placement -> Placement
shift dx dy at = at {x = at.x + dx, y = at.y + dy}

-- | Where a piece enters: centred, straddling the edge of the visible field.
-- The argument is the number of hidden rows above it.
spawnAt :: Int -> Piece -> Placement
spawnAt hiddenRows p = Placement {piece = p, facing = Spawn, x = 3, y = hiddenRows - 2}

turnFacing :: Turn -> Facing -> Facing
turnFacing turn from = toEnum ((fromEnum from + quarters) `mod` 4)
  where
    quarters = case turn of
      Clockwise -> 1
      HalfTurn -> 2
      CounterClockwise -> 3

-- | Displacements to try, in order, when turning a piece. Board coordinates:
-- a negative @dy@ moves the piece up.
kicks :: Piece -> Facing -> Turn -> [(Int, Int)]
kicks O _ _ = [(0, 0)]
kicks _ from HalfTurn = flipY (halfTurnKicks from)
kicks p from turn = flipY (map (`minus` unkicked) displacements)
  where
    offsets = if p == I then offsetsI else offsetsJLSTZ
    displacements = zipWith minus (offsets from) (offsets (turnFacing turn from))
    -- SRS offset data is relative to true rotation; ours is bounding-box
    -- rotation, so the first entry is the difference between the two.
    unkicked = case displacements of
      d : _ -> d
      [] -> (0, 0)

flipY :: [(Int, Int)] -> [(Int, Int)]
flipY = map \(dx, dy) -> (dx, negate dy)

minus :: (Int, Int) -> (Int, Int) -> (Int, Int)
minus (ax, ay) (bx, by) = (ax - bx, ay - by)

-- SRS offset data, with y pointing up as it is usually published.

offsetsJLSTZ :: Facing -> [(Int, Int)]
offsetsJLSTZ = \case
  East -> [(0, 0), (1, 0), (1, -1), (0, 2), (1, 2)]
  West -> [(0, 0), (-1, 0), (-1, -1), (0, 2), (-1, 2)]
  _ -> replicate 5 (0, 0)

offsetsI :: Facing -> [(Int, Int)]
offsetsI = \case
  Spawn -> [(0, 0), (-1, 0), (2, 0), (-1, 0), (2, 0)]
  East -> [(-1, 0), (0, 0), (0, 0), (0, 1), (0, -2)]
  South -> [(-1, 1), (1, 1), (-2, 1), (1, 0), (-2, 0)]
  West -> [(0, 1), (0, 1), (0, 1), (0, -1), (0, 2)]

-- | SRS does not define half turns; these are the usual SRS+ style kicks.
halfTurnKicks :: Facing -> [(Int, Int)]
halfTurnKicks = \case
  Spawn -> [(0, 0), (0, 1), (1, 1), (-1, 1), (1, 0), (-1, 0)]
  South -> [(0, 0), (0, -1), (-1, -1), (1, -1), (-1, 0), (1, 0)]
  East -> [(0, 0), (1, 0), (1, 2), (1, 1), (0, 2), (0, 1)]
  West -> [(0, 0), (-1, 0), (-1, 2), (-1, 1), (0, 2), (0, 1)]
