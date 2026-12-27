-- | Computer players: a one-ply search over every reachable hard drop, scored
-- by a hand-tuned board heuristic.
module RedTetris.Bot
  ( Difficulty (..)
  , actionInterval
  , plan
  ) where

import Data.List (mapAccumL, maximumBy, transpose)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe, maybeToList)
import Data.Ord (comparing)
import RedTetris.Board (Board)
import RedTetris.Board qualified as Board
import RedTetris.Engine (Action (..), Game (..), turned)
import RedTetris.Piece
import RedTetris.Rng (Rng, Stream (..), unit)
import RedTetris.Rules (Millis)

data Difficulty = Easy | Medium | Hard | Master
  deriving stock (Eq, Show, Enum, Bounded)

-- | Time between two actions.
actionInterval :: Difficulty -> Millis
actionInterval = \case
  Easy -> 260
  Medium -> 145
  Hard -> 85
  Master -> 50

-- | How far off the judgement of a position may be.
noise :: Difficulty -> Double
noise = \case
  Easy -> 3.5
  Medium -> 0.9
  Hard -> 0.2
  Master -> 0

-- | Whether the bot keeps the right-hand column open to score Tetrises.
buildsWell :: Difficulty -> Bool
buildsWell = (`elem` [Hard, Master])

-- | The actions that place the current piece, ending in a hard drop.
plan :: Difficulty -> Game -> Rng -> ([Action], Rng)
plan difficulty game rng = case NonEmpty.nonEmpty (inPlay ++ fromHold) of
  Nothing -> ([HardDrop], rng)
  Just candidates -> (actions, rng')
    where
      (rng', judged) = mapAccumL judge rng candidates
      actions = snd (firstMaximumOn fst judged)
  where
    inPlay = concatMap (drops game.board []) (maybeToList game.active)
    fromHold =
      [ candidate
      | difficulty /= Easy
      , game.canHold
      , Just current <- [game.active]
      , let next :> _ = game.upcoming
            swapped = fromMaybe next game.held
            entry = spawnAt Board.hiddenRows swapped
      , swapped /= current.piece
      , Board.fits game.board entry
      , candidate <- drops game.board [Hold] entry
      ]

    judge r (board, actions) = (r', (evaluate difficulty (length cleared) after + offset, actions))
      where
        (after, cleared) = Board.clearFullRows board
        (offset, r')
          | noise difficulty > 0 = let (u, next) = unit r in ((u * 2 - 1) * noise difficulty, next)
          | otherwise = (0, r)

-- | Like 'maximumBy', but the earliest of equals wins.
firstMaximumOn :: Ord b => (a -> b) -> NonEmpty a -> a
firstMaximumOn key = maximumBy (comparing key) . NonEmpty.reverse

-- | Every board reachable by turning, sliding and dropping a piece from where
-- it is, with the actions that lead there.
drops :: Board -> [Action] -> Placement -> [(Board, [Action])]
drops board prefix start =
  [ (Board.stamp landed board, prefix ++ turns ++ slides ++ [HardDrop])
  | target <- if start.piece == O then [Spawn] else [minBound .. maxBound]
  , (turns, at) <- turnTo target
  , (slides, moved) <- sidewaysFrom at
  , let landed = Board.landing board moved
  , not (Board.onlyHidden landed)
  ]
  where
    turnTo target
      | target == start.facing = [([], start)]
      | otherwise =
          [ ([Rotate turn], at)
          | turn <- [minBound .. maxBound]
          , turnFacing turn start.facing == target
          , Just (_, at) <- [turned board turn start]
          ]

    -- Left to right, so that equally good positions are ranked consistently.
    sidewaysFrom at = reverse (reach MoveLeft (-1) at) ++ [([], at)] ++ reach MoveRight 1 at
    reach move dx at =
      takeWhile
        (Board.fits board . snd)
        [(replicate n move, shift (n * dx) 0 at) | n <- [1 ..]]

-- | How good a board looks; higher is better.
evaluate :: Difficulty -> Int -> Board -> Double
evaluate difficulty cleared board =
  clearReward
    + wellBonus
    - fromIntegral (sum heights) * 0.52
    - fromIntegral holes * 6.8
    - fromIntegral coveredCells * 0.25
    - fromIntegral bumpiness * 0.36
    - dangerPenalty
  where
    heights = Board.columnHeights board
    tallest = maximum heights
    (holes, coveredCells) = buriedCells board

    keepsWell = buildsWell difficulty && tallest <= 11
    surface = if keepsWell then init heights else heights
    bumpiness = sum (zipWith (\a b -> abs (a - b)) surface (drop 1 surface))

    clearReward
      | not (buildsWell difficulty) = fromIntegral cleared * 3.5
      | tallest > 12 = fromIntegral cleared * 7.5
      | otherwise = case cleared of
          0 -> 0
          1 -> 1.4
          2 -> 3.8
          3 -> 7.2
          _ -> 16.5 :: Double

    wellBonus = case reverse heights of
      well : edge : _ | keepsWell -> fromIntegral (min 4 (max 0 (edge - well))) * 0.55
      _ -> 0

    dangerPenalty = if tallest > 12 then fromIntegral (tallest - 12) * 2.4 else 0

-- | The number of empty cells with something above them, and the total number
-- of blocks sitting above such cells.
buriedCells :: Board -> (Int, Int)
buriedCells board = (length depths, sum depths)
  where
    depths = concatMap (go 0) (transpose (Board.rows board))
    go :: Int -> [Board.Cell] -> [Int]
    go _ [] = []
    go above (cell : below)
      | cell /= Board.Empty = go (above + 1) below
      | above > 0 = above : go above below
      | otherwise = go above below
