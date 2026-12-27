-- | Deterministic randomness: a Mulberry32 generator and the 7-bag piece
-- sequence built on it. The same seed gives the same game, bit for bit, as V2.
module RedTetris.Rng
  ( Rng
  , Stream (..)
  , below
  , fromSeed
  , pieces
  , prefix
  , unit
  ) where

import Data.Bits (shiftR, xor, (.|.))
import Data.Vector qualified as V
import Data.Word (Word32)
import RedTetris.Piece (Piece, allPieces)

newtype Rng = Rng Word32
  deriving stock (Eq, Show)

fromSeed :: Word32 -> Rng
fromSeed = Rng

next :: Rng -> (Word32, Rng)
next (Rng previous) = (t2 `xor` (t2 `shiftR` 14), Rng state)
  where
    state = previous + 0x6d2b79f5
    t1 = (state `xor` (state `shiftR` 15)) * (1 .|. state)
    t2 = (t1 + (t1 `xor` (t1 `shiftR` 7)) * (61 .|. t1)) `xor` t1

-- | A number in @[0, 1)@.
unit :: Rng -> (Double, Rng)
unit rng = (fromIntegral word / 4294967296, rng')
  where
    (word, rng') = next rng

-- | A whole number in @[0, n)@.
below :: Int -> Rng -> (Int, Rng)
below n rng = (floor (u * fromIntegral n), rng')
  where
    (u, rng') = unit rng

-- | An endless sequence. Unlike a list it cannot run out, so drawing the next
-- piece is total.
data Stream a = a :> ~(Stream a)

infixr 5 :>

prefix :: Int -> Stream a -> [a]
prefix n (a :> rest)
  | n <= 0 = []
  | otherwise = a : prefix (n - 1) rest

-- | The endless 7-bag sequence for a seed. It is produced lazily and shared by
-- everyone in a room, so all players are dealt the same pieces.
pieces :: Rng -> Stream Piece
pieces rng = foldr (:>) (pieces rng') dealt
  where
    (dealt, rng') = bag rng

-- | One of each piece, in Fisher-Yates order.
bag :: Rng -> ([Piece], Rng)
bag rng0 = (V.toList shuffled, rng')
  where
    (shuffled, rng') = foldl' swap (V.fromList allPieces, rng0) [6, 5 .. 1]
    swap (v, rng) i = (v V.// [(i, v V.! j), (j, v V.! i)], rng1)
      where
        (j, rng1) = below (i + 1) rng
