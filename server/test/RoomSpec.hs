module RoomSpec (spec) where

import Control.Monad (foldM, forM_, replicateM_)
import Data.Foldable (toList)
import Data.List (nub)
import Data.Text (Text)
import Data.Text qualified as Text
import RedTetris.Bot (Difficulty (..), plan)
import RedTetris.Engine (Action (..), Attack (..), Game (..))
import RedTetris.Piece (Placement (..))
import RedTetris.Rng (fromSeed, prefix)
import RedTetris.Room
import RedTetris.Rules (GarbageStyle (..), Mode (..))
import Test.Hspec hiding (after)
import Test.QuickCheck

alice, bob, carol :: PlayerId
alice = PlayerId "a"
bob = PlayerId "b"
carol = PlayerId "c"

-- | A room after some commands, none of which may be refused.
after :: [Act ()] -> IO Room
after = flip continue (newRoom "arena" 1)

continue :: [Act ()] -> Room -> IO Room
continue commands room = foldM step room commands
  where
    step current command = case perform command current of
      (Right (), next, _) -> pure next
      (Left reason, _, _) -> fail ("refused: " <> show reason)

signalsOf :: Act () -> Room -> [Signal]
signalsOf command room = let (_, _, signals) = perform command room in signals

-- | Alice and Bob, past the countdown.
duel :: OptionsPatch -> [Act ()]
duel patch =
  [join alice "Alice" False, join bob "Bob" False, setOptions alice patch, start 7 alice, countdown]

countdown :: Act ()
countdown = replicateM_ (3 * countdownStep `div` tickLength) tick

keep :: OptionsPatch
keep = OptionsPatch Nothing Nothing Nothing Nothing Nothing

games :: Room -> [Game]
games room = [game | seat <- room.seats, game <- gameOf seat.stage]
  where
    gameOf = \case
      InPlay game -> [game]
      Done _ _ game -> [game]
      _ -> []

statuses :: Room -> [(Text, String)]
statuses room = [(seat.name, status seat.stage) | seat <- room.seats]
  where
    status = \case
      Watching -> "watching"
      Ready -> "ready"
      InPlay _ -> "playing"
      Done result _ _ -> show result

said :: Room -> [Text]
said room = map (.text) (toList room.chatLog)

spec :: Spec
spec = describe "room" do
  describe "membership" do
    it "makes the first human host" do
      room <- after [join alice "Alice" False, join bob "Bob" False]
      room.host `shouldBe` alice
    it "refuses a name that is taken, ignoring case" do
      room <- after [join alice "Alice" False]
      refusal (join bob "aLICE" False) room `shouldBe` Just DuplicateName
    it "refuses a thirteenth player" do
      room <- after [join (PlayerId name) name False | n <- [1 .. 12 :: Int], let name = Text.pack ("p" <> show n)]
      refusal (join alice "Alice" False) room `shouldBe` Just RoomFull
    it "passes the host role on to a human, never to a bot" do
      room <- after [join alice "Alice" False, addBot alice Easy, join bob "Bob" False, leave alice]
      room.host `shouldBe` bob
      said room `shouldContain` ["Bob is now room host"]
    it "is deserted once only bots are left" do
      room <- after [join alice "Alice" False, addBot alice Easy]
      deserted room `shouldBe` False
      left <- continue [leave alice] room
      deserted left `shouldBe` True

  describe "host privileges" do
    it "keep others from running the room" do
      room <- after [join alice "Alice" False, join bob "Bob" False]
      forM_ [start 1 bob, addBot bob Easy, kick bob alice, setOptions bob keep] \command ->
        refusal command room `shouldBe` Just NotHost
    it "allow kicking a player" do
      room <- after [join alice "Alice" False, join bob "Bob" False]
      signalsOf (kick alice bob) room `shouldContain` [Evicted bob "Removed from room by host"]
      kicked <- continue [kick alice bob] room
      map (.name) kicked.seats `shouldBe` ["Alice"]
    it "don't allow changes during a match" do
      room <- after (duel keep)
      forM_ [addBot alice Easy, setOptions alice keep, toggleSpectate alice] \command ->
        refusal command room `shouldBe` Just MatchInProgress

  describe "bots" do
    it "get distinct names, reusing free ones" do
      room <- after [join alice "Alice" False, addBot alice Master, addBot alice Master]
      map (.name) room.seats `shouldBe` ["Alice", "BOT-MAS-1", "BOT-MAS-2"]
      refilled <- continue [kick alice (seatNamed "BOT-MAS-1" room), addBot alice Master] room
      map (.name) refilled.seats `shouldBe` ["Alice", "BOT-MAS-2", "BOT-MAS-1"]
      length (nub (map (.ident) refilled.seats)) `shouldBe` 3
    it "are limited to seven" do
      room <- after (join alice "Alice" False : replicate 7 (addBot alice Easy))
      refusal (addBot alice Easy) room `shouldBe` Just TooManyBots

  describe "a match" do
    it "needs a player" do
      room <- after [join alice "Alice" True]
      refusal (start 1 alice) room `shouldBe` Just NoPlayers
    it "counts down before anyone can move" do
      room <- after [join alice "Alice" False, start 7 alice]
      room.phase `shouldBe` Countdown 2400
      still <- continue [move alice MoveLeft] room
      map (.active) (games still) `shouldBe` map (.active) (games room)
      playing <- continue [countdown] room
      playing.phase `shouldBe` Playing
    it "deals everyone the same pieces" do
      room <- after [join alice "Alice" False, join bob "Bob" False, addBot alice Easy, start 7 alice]
      let dealt = [(fmap (.piece) game.active, prefix 30 game.upcoming) | game <- games room]
      length dealt `shouldBe` 3
      length (nub dealt) `shouldBe` 1
    it "leaves latecomers and spectators out of it" do
      room <- after [join carol "Carol" True, toggleSpectate carol, toggleSpectate carol]
      statuses room `shouldBe` [("Carol", "watching")]
      late <- after (duel keep ++ [join carol "Carol" False])
      statuses late `shouldBe` [("Alice", "playing"), ("Bob", "playing"), ("Carol", "watching")]
    it "is won by the last player standing" do
      room <- after (duel keep)
      over <- continue (replicate 30 (move bob HardDrop)) room
      statuses over `shouldBe` [("Alice", "Won"), ("Bob", "Lost")]
      over.phase `shouldBe` Finished (Just "Alice")
      map (.wins) over.seats `shouldBe` [1, 0]
    it "is won when the opponent leaves" do
      room <- after (duel keep ++ [leave bob])
      room.phase `shouldBe` Finished (Just "Alice")
    it "goes on alone when it was started alone" do
      room <- after [join alice "Alice" False, start 7 alice, countdown, tick]
      room.phase `shouldBe` Playing
      over <- continue (replicate 30 (move alice HardDrop)) room
      over.phase `shouldBe` Finished Nothing
    it "goes to the best score in a marathon" do
      room <- after (duel keep {mode = Just Marathon} ++ [replicateM_ 5 (move bob SoftDrop)])
      half <- continue (replicate 30 (move alice HardDrop)) room
      half.phase `shouldBe` Playing
      over <- continue (replicate 30 (move bob HardDrop)) half
      over.phase `shouldBe` Finished (Just "Alice")
    it "can be played again" do
      room <- after (duel keep ++ [leave bob, start 8 alice])
      statuses room `shouldBe` [("Alice", "playing")]

  describe "a match between bots" $
    it "always ends with exactly one winner" $
      withMaxSuccess 6 $ property \seed ->
        ioProperty do
          room <-
            after
              [ join alice "Alice" True
              , addBot alice Easy
              , addBot alice Easy
              , addBot alice Medium
              , setOptions alice keep {startLevel = Just 18, garbage = Just Indestructible}
              , start seed alice
              ]
          let over = until (not . running) (\r -> let (_, next, _) = perform tick r in next) room
              results = map snd (statuses over)
          pure $
            conjoin
              [ filter (== "Won") results === ["Won"]
              , length (filter (== "Lost") results) === 2
              , take 1 results === ["watching"]
              , property case over.phase of
                  Finished (Just _) -> True
                  _ -> False
              ]

  describe "attacks" do
    it "reach living opponents only" do
      room <- after (duel keep ++ [join carol "Carol" True])
      attacked <- untilAttack room
      statuses attacked `shouldContain` [("Carol", "watching")]
      let received = [(seat.ident, sum (map (.lines) game.incoming)) | seat@Seat {stage = InPlay game} <- attacked.seats]
      lookup bob received `shouldSatisfy` maybe False (> 0)
      lookup alice received `shouldBe` Just 0
    it "stay home when garbage is off" do
      room <- after (duel keep {garbage = Just Off})
      quiet <- untilAttack room
      sum (map (.sent) (games quiet)) `shouldSatisfy` (> 0)
      concatMap (.incoming) (games quiet) `shouldBe` []

  describe "chat" do
    it "trims messages and drops empty ones" do
      room <- after [join alice "Alice" False, chat alice (" " <> Text.replicate 200 "x" <> " "), chat alice "  "]
      map Text.length (drop 1 (said room)) `shouldBe` [140]
    it "remembers the last fifty lines" do
      room <- after (join alice "Alice" False : [chat alice (Text.pack (show n)) | n <- [1 .. 60 :: Int]])
      (length (said room), take 1 (said room)) `shouldBe` (50, ["11"])
  where
    seatNamed wanted room = case [seat.ident | seat <- room.seats, seat.name == wanted] of
      ident : _ -> ident
      [] -> error "no such seat"

    -- Alice plays like a bot until she has sent something.
    untilAttack = go (400 :: Int)
      where
        go n room
          | n == 0 = fail "nobody attacked"
          | any ((> 0) . (.sent)) (games room) = pure room
          | otherwise = go (n - 1) =<< continue (turnOf alice room) room
    turnOf ident room =
      [ move ident action
      | Seat {ident = other, stage = InPlay game} <- room.seats
      , other == ident
      , action <- fst (plan Master game (fromSeed 0))
      ]
