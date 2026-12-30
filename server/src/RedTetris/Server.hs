-- | HTTP and WebSocket front end.
module RedTetris.Server
  ( Config (..)
  , app
  , serve
  ) where

import Control.Concurrent.Async (race_)
import Control.Concurrent.STM (atomically)
import Control.Exception (handle)
import Control.Monad (forever)
import Data.Aeson (eitherDecode, encode, object, (.=))
import Data.Text (Text)
import Data.Text qualified as Text
import Network.HTTP.Types (hCacheControl, hContentType, status200, status404)
import Network.Wai
import Network.Wai.Handler.Warp qualified as Warp
import Network.Wai.Handler.WebSockets (websocketsOr)
import Network.WebSockets qualified as WS
import RedTetris.Hub (Hub, Stats (..))
import RedTetris.Hub qualified as Hub
import RedTetris.Outbox qualified as Outbox
import RedTetris.Protocol (ServerMessage (Malformed))
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath (takeExtension, (</>))

data Config = Config
  { port :: Warp.Port
  , -- | Where the built client is.
    clientDirectory :: FilePath
  }

serve :: Config -> IO ()
serve config = Hub.withHub \hub -> do
  putStrLn ("Red Tetris (Elm & Haskell) listening on http://localhost:" <> show config.port)
  Warp.run config.port (app config.clientDirectory hub)

app :: FilePath -> Hub -> Application
app clientDirectory hub request = case pathInfo request of
  ["ws"] -> websocketsOr options (session hub) (notFound) request
  ["api", "health"] -> health hub request
  "api" : _ -> notFound request
  path -> static clientDirectory path request
  where
    -- Nothing a client has to say is longer than a chat message.
    options =
      WS.defaultConnectionOptions
        { WS.connectionFramePayloadSizeLimit = WS.SizeLimit 4096
        , WS.connectionMessageDataSizeLimit = WS.SizeLimit 4096
        }

-- | One client's connection, from handshake to hang-up.
session :: Hub -> WS.ServerApp
session hub pending = do
  connection <- WS.acceptRequest pending
  handle hungUp $ WS.withPingPong WS.defaultPingPongOptions connection \conn ->
    Hub.withClient hub \client -> race_ (writer conn client) (reader conn client)
  where
    writer conn client = forever $ atomically (Outbox.next client.outbox) >>= WS.sendTextData conn
    reader conn client =
      forever $
        WS.receiveData conn >>= \bytes -> case eitherDecode bytes of
          Right message -> Hub.handle hub client message
          Left problem -> atomically (Outbox.push client.outbox (encode (Malformed (Text.pack problem))))

    hungUp :: WS.ConnectionException -> IO ()
    hungUp _ = pure ()

health :: Hub -> Application
health hub _ respond = do
  Stats {roomCount, playerCount} <- Hub.stats hub
  respond . responseLBS status200 [(hContentType, "application/json")] . encode $
    object ["status" .= ("ok" :: Text), "rooms" .= roomCount, "players" .= playerCount]

-- | Serve the client. Only names that are really in the directory are served,
-- so there is no way to climb out of it; everything else gets the page.
static :: FilePath -> [Text] -> Application
static directory path request respond = do
  exists <- doesDirectoryExist directory
  files <- if exists then listDirectory directory else pure []
  let wanted = case path of
        [file] | Text.unpack file `elem` files -> Text.unpack file
        _ -> "index.html"
  if wanted `elem` files
    then respond (responseFile status200 (headers wanted) (directory </> wanted) Nothing)
    else notFound request respond
  where
    headers file = [(hContentType, mimeType file), (hCacheControl, "no-cache")]
    mimeType file = case takeExtension file of
      ".html" -> "text/html; charset=utf-8"
      ".js" -> "text/javascript; charset=utf-8"
      ".css" -> "text/css; charset=utf-8"
      ".svg" -> "image/svg+xml"
      ".woff2" -> "font/woff2"
      _ -> "application/octet-stream"

notFound :: Application
notFound _ respond = respond (responseLBS status404 [(hContentType, "text/plain")] "Not found")
