module ProtocolSpec (spec) where

import Data.Aeson (decode, eitherDecode)
import Data.ByteString.Lazy (ByteString)
import Data.Either (isLeft)
import Data.Maybe (isNothing)
import RedTetris.Bot (Difficulty (..))
import RedTetris.Engine (Action (..))
import RedTetris.Piece (Turn (..))
import RedTetris.Protocol
import RedTetris.Room (OptionsPatch (..), PlayerId (..))
import RedTetris.Rules (GarbageStyle (..), Mode (..))
import Test.Hspec

spec :: Spec
spec = describe "protocol" do
  it "decodes every kind of request" do
    let decodes text = (decode text `shouldBe`) . Just
    "{\"type\":\"join\",\"room\":\" arena \",\"player\":\"Al-1_\"}" `decodes` Join "arena" "Al-1_" False
    "{\"type\":\"join\",\"room\":\"arena\",\"player\":\"Al\",\"spectate\":true}" `decodes` Join "arena" "Al" True
    "{\"type\":\"leave\"}" `decodes` Leave
    "{\"type\":\"options\",\"mode\":\"sprint\",\"garbage\":\"off\"}"
      `decodes` SetOptions (OptionsPatch (Just Sprint) Nothing (Just Off) Nothing Nothing)
    "{\"type\":\"toggleSpectate\"}" `decodes` ToggleSpectate
    "{\"type\":\"addBot\",\"difficulty\":\"master\"}" `decodes` AddBot Master
    "{\"type\":\"kick\",\"id\":\"bot-1\"}" `decodes` Kick (PlayerId "bot-1")
    "{\"type\":\"start\"}" `decodes` Start
    "{\"type\":\"move\",\"action\":\"180\"}" `decodes` Move (Rotate HalfTurn)
    "{\"type\":\"chat\",\"text\":\"GG!\"}" `decodes` Chat "GG!"

  it "rejects what V2 would have let through or crashed on" do
    let rejects text = (eitherDecode text :: Either String ClientMessage) `shouldSatisfy` isLeft
    mapM_
      rejects
      [ "{\"type\":\"addBot\",\"difficulty\":\"nightmare\"}"
      , "{\"type\":\"addBot\",\"difficulty\":{}}"
      , "{\"type\":\"options\",\"mode\":\"chess\"}"
      , "{\"type\":\"options\",\"startLevel\":\"high\"}"
      , "{\"type\":\"move\",\"action\":\"UP\"}"
      , "{\"type\":\"fly\"}"
      , "[]"
      , "" :: ByteString
      ]

  it "accepts only names of 2 to 16 plain characters" do
    map (isNothing . parseName) ["a", "Alice Bob", "élan", "abcdefghijklmnopq", ""] `shouldBe` replicate 5 True
    mapM parseName ["ab", "abcdefghijklmnop"] `shouldBe` Just ["ab", "abcdefghijklmnop"]
