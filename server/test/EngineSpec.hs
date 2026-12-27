module EngineSpec (spec) where

import Data.List (isInfixOf)
import Data.Maybe (isJust)
import Fixtures (dealing, rowsOf)
import RedTetris.Board (Cell (..))
import RedTetris.Board qualified as Board
import RedTetris.Engine
import RedTetris.Piece
import RedTetris.Rng (fromSeed, pieces)
import RedTetris.Rules
import Test.Hspec
import Test.QuickCheck

-- | A game whose lowest rows look like this, dealt these pieces.
gameWith :: [String] -> String -> Game
gameWith bottom dealt = (newGame defaultOptions 20 (dealing dealt)) {board = boardWith bottom}

boardWith :: [String] -> Board.Board
boardWith bottom = Board.fromRows (replicate (24 - length bottom) (replicate 10 Empty) ++ map (map cell) bottom)
  where
    cell c = if c == '.' then Empty else Garbage

run :: Options -> [Action] -> Game -> Game
run options actions game = foldl (\g action -> maybe g (.game) (act options action g)) game actions

attackOf :: Int -> Attack
attackOf count = Attack {lines = count, hole = 0, delay = 0}

spec :: Spec
spec = describe "engine" do
  describe "lock delay" do
    let grounded = (gameWith [] "OIJ") {active = Just (Placement O Spawn 4 22)}
        wiggle game (n, side) =
          let waited = (tick defaultOptions 200 game).game
           in (run defaultOptions [side] waited) {score = n}
        wiggled n = foldl wiggle grounded (zip [1 .. n] (cycle [MoveLeft, MoveRight]))

    it "restarts when a grounded piece moves" do
      (wiggled maxLockResets).lockClock `shouldBe` 0
      (wiggled maxLockResets).placed `shouldBe` 0
    it "stops restarting after fifteen moves" do
      (wiggled (maxLockResets + 1)).lockClock `shouldBe` 200
      (tick defaultOptions 300 (wiggled (maxLockResets + 1))).game.placed `shouldBe` 1

  describe "garbage" do
    let dropWith attacks game = maybe (error "no step") id (act defaultOptions HardDrop game {incoming = attacks})

    it "waits until it has been announced long enough" do
      let step = dropWith [(attackOf 2) {delay = 50}] (gameWith [] "OIJ")
      step.game.incoming `shouldBe` [(attackOf 2) {delay = 50}]
      rowsOf step.game.board `shouldNotSatisfy` any ("GG" `isInfixOf`)
    it "lands at most eight rows at a time" do
      let step = dropWith [attackOf 5, attackOf 6] (gameWith [] "OIJ")
      length (filter (== ".GGGGGGGGG") (rowsOf step.game.board)) `shouldBe` 8
      map (.lines) step.game.incoming `shouldBe` [3]
    it "is held back by clearing a line" do
      let step = dropWith [attackOf 4] (gameWith ["GGGG..GGGG", "GGGG..GGGG"] "OIJ")
      step.game.lines `shouldBe` 2
      -- A perfect double sends 1 + 6 lines: 4 are cancelled, 3 go out.
      step.attack `shouldBe` 3
      step.game.incoming `shouldBe` []
    it "ends the game when it pushes the stack off the board" do
      let tower = replicate 18 "GG........"
      let step = dropWith [attackOf 8] (gameWith tower "OIJ")
      step.outcome `shouldBe` ToppedOut
      last step.fx `shouldBe` KnockedOut "TOP OUT"

  it "never clears steel" do
    let (board, _) = Board.pushUp 2 Board.SolidSteel (Board.empty 20)
    snd (Board.clearFullRows board) `shouldBe` []

  it "allows one hold per piece" do
    let first = run defaultOptions [Hold] (gameWith [] "ITOJ")
    (first.held, fmap (.piece) first.active) `shouldBe` (Just I, Just T)
    (() <$ act defaultOptions Hold first) `shouldBe` Nothing
    let second = run defaultOptions [HardDrop, Hold] first
    (second.held, fmap (.piece) second.active) `shouldBe` (Just O, Just I)

  it "grows boards with the ground resizer" do
    let rowsFor = visibleRowsFor defaultOptions {groundResizer = True}
    map rowsFor [1, 3, 10] `shouldBe` [20, 24, 28]
    visibleRowsFor defaultOptions 5 `shouldBe` 20

  it "keeps every game consistent, whatever is thrown at it" $
    property $ forAll (listOf input) \inputs seed ->
      let start = newGame defaultOptions {startLevel = 12} 20 (pieces (fromSeed seed))
          final = foldl feed start inputs
       in counterexample (unlines (rowsOf final.board)) $
            conjoin
              [ length (rowsOf final.board) === 24
              , all ((== 10) . length) (rowsOf final.board) === True
              , maybe True (Board.fits final.board) final.active === True
              , property (final.lockResets <= maxLockResets && final.score >= 0)
              , -- At rest, no complete row is left behind.
                snd (Board.clearFullRows final.board) === []
              , property (isJust final.active || final.placed > 0)
              ]
  where
    feed game = \case
      Left action -> run defaultOptions [action] game
      Right (Left elapsed) -> (tick defaultOptions elapsed game).game
      Right (Right count) -> receive (attackOf count) game
    input =
      frequency
        [ (8, Left <$> elements ([MoveLeft, MoveRight, SoftDrop, HardDrop, Hold] ++ map Rotate [minBound ..]))
        , (3, Right . Left <$> choose (1, 400))
        , (1, Right . Right <$> choose (1, 10))
        ]
