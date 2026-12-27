-- | The playing field. Row 0 is the top; the first 'hiddenRows' rows are above
-- the visible area.
module RedTetris.Board
  ( Board
  , Cell (..)
  , GarbageRow (..)
  , clearFullRows
  , columnHeights
  , empty
  , fits
  , fromRows
  , get
  , hiddenRows
  , isClean
  , landing
  , onlyHidden
  , pushUp
  , rows
  , solidAt
  , spectrum
  , stamp
  , visible
  , visibleRows
  , width
  ) where

import Data.List (partition)
import Data.Vector (Vector)
import Data.Vector qualified as V
import RedTetris.Piece (Piece, Placement (..), cellsOf, shift)

data Cell
  = Empty
  | Filled Piece
  | -- | A garbage block that clears like any other.
    Garbage
  | -- | A garbage block that never clears.
    Steel
  deriving stock (Eq, Show)

newtype Board = Board (Vector (Vector Cell))
  deriving stock (Eq, Show)

width :: Int
width = 10

hiddenRows :: Int
hiddenRows = 4

-- | An empty board with this many visible rows.
empty :: Int -> Board
empty shown = Board (V.replicate (hiddenRows + shown) emptyRow)

emptyRow :: Vector Cell
emptyRow = V.replicate width Empty

fromRows :: [[Cell]] -> Board
fromRows = Board . V.fromList . map V.fromList

-- | Every row, hidden ones included.
rows :: Board -> [[Cell]]
rows (Board grid) = map V.toList (V.toList grid)

visible :: Board -> [[Cell]]
visible = drop hiddenRows . rows

height :: Board -> Int
height (Board grid) = V.length grid

visibleRows :: Board -> Int
visibleRows board = height board - hiddenRows

get :: Board -> Int -> Int -> Cell
get (Board grid) x y = grid V.! y V.! x

-- | Whether a square blocks movement. Walls and floor do; the open sky doesn't.
solidAt :: Board -> (Int, Int) -> Bool
solidAt board (x, y)
  | x < 0 || x >= width || y >= height board = True
  | y < 0 = False
  | otherwise = get board x y /= Empty

fits :: Board -> Placement -> Bool
fits board = not . any (solidAt board) . cellsOf

-- | Where a placement ends up when dropped straight down.
landing :: Board -> Placement -> Placement
landing board at
  | fits board lower = landing board lower
  | otherwise = at
  where
    lower = shift 0 1 at

-- | Whether a placement lies entirely above the visible area.
onlyHidden :: Placement -> Bool
onlyHidden = all ((< hiddenRows) . snd) . cellsOf

-- | Write a placement into the board.
stamp :: Placement -> Board -> Board
stamp at board@(Board grid) = Board (V.accum colour grid squares)
  where
    squares = [(y, x) | (x, y) <- cellsOf at, y >= 0, y < height board, x >= 0, x < width]
    colour row x = row V.// [(x, Filled at.piece)]

-- | Remove complete rows, returning their indices from top to bottom.
clearFullRows :: Board -> (Board, [Int])
clearFullRows board@(Board grid)
  | null full = (board, [])
  | otherwise = (Board (V.replicate (length full) emptyRow <> V.fromList (map snd kept)), map fst full)
  where
    (full, kept) = partition (V.all clears . snd) (V.toList (V.indexed grid))
    clears cell = cell /= Empty && cell /= Steel

data GarbageRow
  = -- | Clearable, with a gap in this column.
    WithHole Int
  | SolidSteel

-- | Push garbage in from below. The flag tells whether blocks were pushed off
-- the top of the board.
pushUp :: Int -> GarbageRow -> Board -> (Board, Bool)
pushUp count kind (Board grid) = (Board (kept <> V.replicate count garbage), V.any (V.any (/= Empty)) lost)
  where
    (lost, kept) = V.splitAt count grid
    garbage = case kind of
      SolidSteel -> V.replicate width Steel
      WithHole hole -> V.generate width \x -> if x == hole then Empty else Garbage

isClean :: Board -> Bool
isClean (Board grid) = V.all (V.all (== Empty)) grid

-- | Height of the stack in each column, hidden rows included.
columnHeights :: Board -> [Int]
columnHeights board@(Board grid) = [columnHeight x | x <- [0 .. width - 1]]
  where
    columnHeight x = maybe 0 (height board -) (V.findIndex ((/= Empty) . (V.! x)) grid)

-- | The skyline opponents see: column heights within the visible area.
spectrum :: Board -> [Int]
spectrum (Board grid) = columnHeights (Board (V.drop hiddenRows grid))
