-- | V3 must play exactly like V2: these tests replay recorded V2 games, one
-- input at a time, and compare the complete state after every step.
module GoldenSpec (spec) where

import Control.Monad (foldM_, forM_)
import Data.Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Fixtures
import RedTetris.Bot qualified as Bot
import RedTetris.Engine
import RedTetris.Piece
import RedTetris.Rng
import Test.Hspec

data Basics = Basics
  { rng :: [(Integer, [Double])]
  , bags :: [(Integer, String)]
  , shapes :: [(String, Int, [(Int, Int)])]
  , turns :: [(String, Int, String, [(Int, Int)])]
  }

instance FromJSON Basics where
  parseJSON = withObject "basics" \o ->
    Basics
      <$> (o .: "rng" >>= traverse \e -> (,) <$> e .: "seed" <*> e .: "values")
      <*> (o .: "bags" >>= traverse \e -> (,) <$> e .: "seed" <*> e .: "pieces")
      <*> o .: "shapes"
      <*> o .: "kicks"

spec :: Spec
spec = describe "parity with V2" do
  describe "basics" $ beforeAll (load "basics" :: IO Basics) do
    it "generates the same random numbers" \basics ->
      forM_ basics.rng \(seed, values) ->
        map (* 4294967296) (take (length values) (numbers (fromSeed (fromInteger seed)))) `shouldBe` values
    it "deals the same pieces" \basics ->
      forM_ basics.bags \(seed, dealt) ->
        concatMap show (prefix (length dealt) (pieces (fromSeed (fromInteger seed)))) `shouldBe` dealt
    it "derives the same shapes" \basics ->
      forM_ basics.shapes \(piece, facing, squares) ->
        cellsOf (Placement (read piece) (toEnum facing) 0 0) `shouldMatchList` squares
    it "derives the same wall kicks" \basics ->
      forM_ basics.turns \(piece, facing, turn, offsets) ->
        (piece, facing, turn, [(dx, negate dy) | (dx, dy) <- kicks (read piece) (toEnum facing) (turnNamed turn)])
          `shouldBe` (piece, facing, turn, offsets)

  it "plays whole games identically" $ replayAll "games"
  it "resolves contrived positions identically" $ replayAll "situations"

  it "makes the same decisions as the V2 bots" do
    choices <- load "bots" :: IO [BotChoice]
    forM_ (zip [0 :: Int ..] choices) \(index, choice) ->
      (index, fst (Bot.plan choice.difficulty choice.state (fromSeed choice.seed))) `shouldBe` (index, choice.plan)
  where
    numbers rng = let (value, rng') = unit rng in value : numbers rng'
    turnNamed :: String -> Turn
    turnNamed = \case
      "cw" -> Clockwise
      "ccw" -> CounterClockwise
      _ -> HalfTurn

replayAll :: FilePath -> Expectation
replayAll name = do
  traces <- load name
  mapM_ replay (traces :: [Trace])

replay :: Trace -> Expectation
replay trace = do
  view trace.game `shouldBe` trace.initial
  foldM_ follow (trace.game, trace.initial) (zip [0 :: Int ..] trace.steps)
  where
    follow (game, expected) (index, recorded) = case recorded.input of
      Incoming attack -> do
        let game' = receive attack game
        pure (game', KeyMap.union (KeyMap.filterWithKey (\k _ -> k == "incoming") (view game')) expected)
      Do action -> compareTo (act trace.options action game)
      Wait elapsed -> compareTo (Just (tick trace.options elapsed game))
      where
        compareTo step = do
          let game' = maybe game (.game) step
              expected' = KeyMap.union recorded.changes expected
          (index, view game') `shouldBe` (index, expected')
          (index, Just (viewStep step)) `shouldBe` (index, recorded.result)
          pure (game', expected')
