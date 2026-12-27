-- | The real server, talked to over real WebSockets.
module ServerSpec (spec) where

import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Monad (forM_, replicateM_)
import Data.Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy (ByteString)
import Data.Functor ((<&>))
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Network.HTTP.Types (status200, status404, statusCode)
import Network.Wai (defaultRequest, pathInfo)
import Network.Wai.Handler.Warp (testWithApplication)
import Network.Wai.Internal (Response (..), ResponseReceived (..))
import Network.WebSockets qualified as WS
import RedTetris.Hub (withHub)
import RedTetris.Server (app)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)
import Test.Hspec

type Message = Object

-- | Run a test against a fresh server; the argument opens connections to it.
withServer :: ((forall a. (WS.Connection -> IO a) -> IO a) -> IO ()) -> IO ()
withServer test = withHub \hub -> testWithApplication (pure (app "nowhere" hub)) \port ->
  test (WS.runClient "127.0.0.1" port "/ws")

say :: WS.Connection -> ByteString -> IO ()
say = WS.sendTextData

-- | Read messages until one of this type satisfies the condition.
await :: WS.Connection -> Text -> (Message -> Bool) -> IO Message
await connection kind wanted = timeout 5_000_000 search >>= maybe (fail ("no such " <> show kind)) pure
  where
    search = do
      bytes <- WS.receiveData connection
      case decode bytes of
        Just message | field "type" message == Just kind && wanted message -> pure message
        _ -> search

anything :: Message -> Bool
anything = const True

field :: FromJSON a => Key -> Message -> Maybe a
field key message = KeyMap.lookup key message >>= decode . encode

player :: Text -> Message -> Maybe Message
player name state = listToMaybe [p | p <- concat (field "players" state), field "name" p == Just name]

inPhase :: Text -> Message -> Bool
inPhase phase state = field "phase" state == Just phase

spec :: Spec
spec = describe "server" do
  it "greets clients and keeps the lobby up to date" $ withServer \connect ->
    connect \watcher -> do
      _ <- await watcher "welcome" anything
      _ <- await watcher "rooms" ((== Just ([] :: [Value])) . field "rooms")
      connect \alice -> do
        say alice "{\"type\":\"join\",\"room\":\"arena\",\"player\":\"Alice\"}"
        listed <- await watcher "rooms" (maybe False (not . null) . rooms)
        (rooms listed >>= listToMaybe >>= field "players") `shouldBe` Just ["Alice" :: Text]
        say alice "{\"type\":\"leave\"}"
        _ <- await alice "left" anything
        _ <- await watcher "rooms" ((== Just []) . rooms)
        pure ()

  it "runs a match between two people" $ withServer \connect ->
    connect \alice -> connect \bob -> do
      say alice "{\"type\":\"join\",\"room\":\"duel\",\"player\":\"Alice\"}"
      _ <- await alice "state" anything
      say bob "{\"type\":\"join\",\"room\":\"duel\",\"player\":\"alice\"}"
      refused <- await bob "error" anything
      field "code" refused `shouldBe` Just ("DUPLICATE_NAME" :: Text)
      say bob "{\"type\":\"join\",\"room\":\"duel\",\"player\":\"Bob\"}"
      joined <- await bob "joined" anything
      length <$> (field "chat" joined :: Maybe [Value]) `shouldBe` Just 1
      say bob "{\"type\":\"start\"}"
      notHost <- await bob "error" anything
      field "code" notHost `shouldBe` Just ("NOT_HOST" :: Text)

      say alice "{\"type\":\"start\"}"
      state <- await bob "state" (inPhase "playing")
      let next name = player name state >>= field "game" >>= field "next" :: Maybe Text
      Text.length <$> next "Alice" `shouldBe` Just 5
      next "Alice" `shouldBe` next "Bob"

      replicateM_ 30 (say bob "{\"type\":\"move\",\"action\":\"drop\"}")
      over <- await alice "state" (inPhase "finished")
      field "winner" over `shouldBe` Just ("Alice" :: Text)

  it "gives the win to whoever stays when the other disconnects" $ withServer \connect ->
    connect \alice -> do
      connect \bob -> do
        say alice "{\"type\":\"join\",\"room\":\"duel\",\"player\":\"Alice\"}"
        _ <- await alice "state" anything
        say bob "{\"type\":\"join\",\"room\":\"duel\",\"player\":\"Bob\"}"
        _ <- await bob "joined" anything
        say alice "{\"type\":\"start\"}"
        _ <- await bob "state" (inPhase "playing")
        pure ()
      over <- await alice "state" (inPhase "finished")
      field "winner" over `shouldBe` Just ("Alice" :: Text)

  it "answers nonsense with an error and carries on" $ withServer \connect ->
    connect \alice -> do
      forM_ ["not json", "{\"type\":\"addBot\",\"difficulty\":{}}"] \nonsense -> do
        say alice nonsense
        problem <- await alice "error" anything
        field "code" problem `shouldBe` Just ("BAD_MESSAGE" :: Text)
      say alice "{\"type\":\"join\",\"room\":\"arena\",\"player\":\"Alice\"}"
      _ <- await alice "joined" anything
      pure ()

  it "serves the client, and nothing outside its directory" $
    withSystemTempDirectory "client" \directory -> withHub \hub -> do
      writeFile (directory </> "index.html") "<!doctype html>"
      writeFile (directory </> "app.js") ""
      let get path = do
            slot <- newEmptyMVar
            _ <- app directory hub defaultRequest {pathInfo = path} \response ->
              ResponseReceived <$ putMVar slot response
            takeMVar slot <&> \case
              ResponseFile status _ file _ -> (statusCode status, drop (length directory + 1) file)
              ResponseBuilder status _ _ -> (statusCode status, "")
              _ -> (0, "")
      get [] `shouldReturn` (statusCode status200, "index.html")
      get ["app.js"] `shouldReturn` (statusCode status200, "app.js")
      get ["..", "app.js"] `shouldReturn` (statusCode status200, "index.html")
      get ["../../etc/passwd"] `shouldReturn` (statusCode status200, "index.html")
      get ["api", "health"] `shouldReturn` (statusCode status200, "")
      get ["api", "nothing"] `shouldReturn` (statusCode status404, "")
  where
    rooms message = field "rooms" message :: Maybe [Message]
