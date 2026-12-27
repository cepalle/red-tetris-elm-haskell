-- | Reads the traces recorded from the V2 engine (see fixtures/generate.ts)
-- and presents V3 games in the same shape.
module Fixtures
  ( Trace (..)
  , Input (..)
  , Recorded (..)
  , BotChoice (..)
  , actionNamed
  , dealing
  , load
  , rowsOf
  , view
  , viewStep
  ) where

import Data.Aeson hiding (Options, defaultOptions)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser)
import Data.ByteString.Lazy qualified as Bytes
import Data.List (uncons)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Vector qualified as V
import Data.Word (Word32)
import RedTetris.Board (Board, Cell (..))
import RedTetris.Board qualified as Board
import RedTetris.Bot (Difficulty (..))
import RedTetris.Engine
import RedTetris.Piece
import RedTetris.Rng (Stream (..), fromSeed, pieces)
import RedTetris.Rules
import RedTetris.Scoring (Spin (..))

-- | A sequence of inputs, with what V2 made of them.
data Trace = Trace {options :: Options, initial :: Object, game :: Game, steps :: [Recorded]}



data Recorded = Recorded
  { input :: Input
  , -- | The parts of the 'view' that the input changed.
    changes :: Object
  , result :: Maybe Value
  }

data Input = Do Action | Wait Millis | Incoming Attack
  deriving stock (Show)

data BotChoice = BotChoice {difficulty :: Difficulty, seed :: Word32, state :: Game, plan :: [Action]}

load :: FromJSON a => FilePath -> IO a
load name = Bytes.readFile ("test/fixtures/" <> name <> ".json") >>= either fail pure . eitherDecode

instance FromJSON Trace where
  parseJSON = withObject "trace" \o -> do
    options <- o .: "options" >>= parseOptions
    initial <- o .: "start"
    game <- o .: "pieces" >>= parseGame initial
    steps <- o .: "steps"
    pure Trace {options, initial, game, steps}

instance FromJSON Recorded where
  parseJSON = withArray "step" \fields -> case V.toList fields of
    [input] -> Recorded <$> parseInput input <*> pure KeyMap.empty <*> pure Nothing
    [input, changes, result] -> Recorded <$> parseInput input <*> parseJSON changes <*> pure (Just result)
    _ -> fail "unexpected step"

instance FromJSON BotChoice where
  parseJSON = withObject "bot choice" \o -> do
    difficulty <-
      o .: "difficulty" >>= \case
        "easy" -> pure Easy
        "medium" -> pure Medium
        "hard" -> pure Hard
        "master" -> pure Master
        other -> fail other
    seed <- o .: "seed"
    start <- o .: "state"
    state <- o .: "pieces" >>= parseGame start
    plan <- map actionNamed <$> o .: "plan"
    pure BotChoice {difficulty, seed, state, plan}

parseInput :: Value -> Parser Input
parseInput = \case
  String name -> pure (Do (actionNamed name))
  other ->
    parseJSON other >>= \case
      String "tick" : rest | [ms] <- rest -> Wait <$> parseJSON ms
      [String "garbage", count, hole, delay] ->
        Incoming <$> (Attack <$> parseJSON count <*> parseJSON hole <*> parseJSON delay)
      _ -> fail "unexpected input"

actionNamed :: Text -> Action
actionNamed = \case
  "left" -> MoveLeft
  "right" -> MoveRight
  "down" -> SoftDrop
  "drop" -> HardDrop
  "cw" -> Rotate Clockwise
  "ccw" -> Rotate CounterClockwise
  "180" -> Rotate HalfTurn
  "hold" -> Hold
  other -> error ("unknown action " <> show other)

parseOptions :: Value -> Parser Options
parseOptions = withObject "options" \o -> do
  mode <-
    o .: "mode" >>= \case
      "battle" -> pure Battle
      "marathon" -> pure Marathon
      "sprint" -> pure Sprint
      other -> fail other
  garbage <-
    o .: "garbage" >>= \case
      "holes" -> pure Holes
      "indestructible" -> pure Indestructible
      "off" -> pure Off
      other -> fail other
  startLevel <- o .: "startLevel"
  pure defaultOptions {mode, garbage, startLevel}

-- | Rebuild a game from a V2 state and the full list of pieces dealt.
parseGame :: Object -> String -> Parser Game
parseGame o dealt = do
  board <- boardFrom <$> o .: "board"
  active <-
    o .: "active" >>= traverse \(letter, facing, x, y) ->
      pure Placement {piece = pieceNamed letter, facing = toEnum facing, x, y}
  drawn <- o .: "drawn"
  held <- fmap pieceNamed <$> o .: "hold"
  canHold <- o .: "canHold"
  incoming <- map (\(count, hole, delay) -> Attack count hole delay) <$> o .: "incoming"
  score <- o .: "score"
  level <- o .: "level"
  count <- o .: "lines"
  combo <- o .: "combo"
  backToBack <- o .: "b2b"
  placed <- o .: "placed"
  sent <- o .: "sent"
  (gravityClock, lockClock, lockResets) <- o .: "clocks"
  lastKick <- o .: "kick"
  pure Game {upcoming = dealing (drop drawn dealt), lines = count, ..}

dealing :: String -> Stream Piece
dealing = foldr ((:>) . pieceNamed) (pieces (fromSeed 0))

pieceNamed :: Char -> Piece
pieceNamed letter = read [letter]

boardFrom :: Text -> Board
boardFrom = Board.fromRows . map (map cell . Text.unpack) . Text.splitOn "/"
  where
    cell = \case
      '.' -> Empty
      'G' -> Garbage
      'X' -> Steel
      letter -> Filled (pieceNamed letter)

rowsOf :: Board -> [String]
rowsOf = map (map letter) . Board.rows
  where
    letter = \case
      Empty -> '.'
      Garbage -> 'G'
      Steel -> 'X'
      Filled piece -> maybe '?' fst (uncons (show piece))

view :: Game -> Object
view game =
  KeyMap.fromList
    [ "board" .= Text.intercalate "/" (map Text.pack (rowsOf game.board))
    , "active" .= fmap (\at -> (show at.piece, fromEnum at.facing, at.x, at.y)) game.active
    , "drawn" .= game.drawn
    , "hold" .= fmap show game.held
    , "canHold" .= game.canHold
    , "incoming" .= [(a.lines, a.hole, a.delay) | a <- game.incoming]
    , "score" .= game.score
    , "level" .= game.level
    , "lines" .= game.lines
    , "combo" .= game.combo
    , "b2b" .= game.backToBack
    , "placed" .= game.placed
    , "sent" .= game.sent
    , "clocks" .= (game.gravityClock, game.lockClock, game.lockResets)
    , "kick" .= game.lastKick
    ]

-- | What a move led to; 'Nothing' for a move without effect.
viewStep :: Maybe Step -> Value
viewStep step =
  object
    [ "attack" .= maybe 0 (.attack) step
    , "outcome" .= case maybe StillPlaying (.outcome) step of
        StillPlaying -> "playing" :: Text
        ToppedOut -> "toppedOut"
        SprintCompleted -> "sprint"
    , "fx" .= map viewFx (maybe [] (.fx) step)
    ]

viewFx :: Fx -> [Value]
viewFx = \case
  HardDropped -> ["hard_drop"]
  GarbageLanded count -> ["garbage_in", toJSON count]
  LevelUp level -> ["level_up", toJSON level]
  KnockedOut label -> ["ko", String label]
  Victory label -> ["win", String label]
  Cleared c ->
    [ kind c
    , String c.label
    , toJSON c.rows
    , toJSON c.combo
    , toJSON c.backToBack
    , toJSON c.attack
    , toJSON (c.spin == Mini)
    ]
  where
    kind c
      | c.perfect = "perfect_clear"
      | c.spin /= NoSpin = "tspin"
      | length c.rows >= 4 = "tetris"
      | otherwise = "clear"
