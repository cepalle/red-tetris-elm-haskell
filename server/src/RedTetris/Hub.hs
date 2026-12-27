-- | Everything that is shared between connections: who is connected, which
-- rooms exist, and the threads that keep them going.
--
-- The game logic lives in "RedTetris.Room"; this module runs its commands in
-- STM transactions and delivers the resulting signals.
module RedTetris.Hub
  ( Client (..)
  , Hub
  , Stats (..)
  , handle
  , stats
  , withClient
  , withHub
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (Async, async, withAsync)
import Control.Concurrent.STM
import Control.Exception (SomeException, bracket, catch, mask_)
import Control.Monad (forM_, forever, unless, void, when)
import Data.Aeson (encode)
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word32)
import GHC.Clock (getMonotonicTimeNSec)
import RedTetris.Outbox (Outbox, Slot (..))
import RedTetris.Outbox qualified as Outbox
import RedTetris.Protocol
import RedTetris.Room (Act, PlayerId (..), Room, Signal (..))
import RedTetris.Room qualified as Room
import System.IO (hPutStrLn, stderr)
import System.Random (randomIO)

data Hub = Hub
  { rooms :: TVar (Map Text (TVar Room))
  , clients :: TVar (Map PlayerId Client)
  , lastClient :: TVar Int
  , -- | Set when the list of rooms should be sent out again.
    stale :: TMVar ()
  }

data Client = Client
  { ident :: PlayerId
  , -- | The room the client is in; everyone else is in the lobby.
    place :: TVar (Maybe Text)
  , outbox :: Outbox
  }

data Stats = Stats {roomCount :: Int, playerCount :: Int}

withHub :: (Hub -> IO a) -> IO a
withHub use = do
  hub <- Hub <$> newTVarIO Map.empty <*> newTVarIO Map.empty <*> newTVarIO 0 <*> newEmptyTMVarIO
  withAsync (forever (publishLobby hub)) \_ -> use hub

stats :: Hub -> IO Stats
stats hub = do
  current <- readTVarIO hub.rooms >>= traverse readTVarIO
  pure Stats {roomCount = Map.size current, playerCount = sum (length . Room.humans <$> current)}

-- | Register a client for as long as an action runs.
withClient :: Hub -> (Client -> IO a) -> IO a
withClient hub = bracket (atomically (connect hub)) (atomically . disconnect hub)

connect :: Hub -> STM Client
connect hub = do
  number <- stateTVar hub.lastClient \n -> (n + 1, n + 1)
  client <- Client (PlayerId (Text.pack ("player-" <> show number))) <$> newTVar Nothing <*> Outbox.new
  modifyTVar' hub.clients (Map.insert client.ident client)
  send client (Welcome client.ident)
  relist hub
  pure client

disconnect :: Hub -> Client -> STM ()
disconnect hub client = do
  modifyTVar' hub.clients (Map.delete client.ident)
  exitRoom hub client

-- | Carry out a client's request.
handle :: Hub -> Client -> ClientMessage -> IO ()
handle hub client = \case
  Join {room, player, spectate} -> enterRoom hub client room player spectate
  Leave -> atomically do
    exitRoom hub client
    returnToLobby hub client Nothing
  Start -> do
    seed <- randomIO
    inRoom (Room.start seed)
  SetOptions patch -> inRoom \me -> Room.setOptions me patch
  ToggleSpectate -> inRoom Room.toggleSpectate
  AddBot difficulty -> inRoom \me -> Room.addBot me difficulty
  Kick target -> inRoom \me -> Room.kick me target
  Move action -> inRoom \me -> Room.move me action
  Chat text -> inRoom \me -> Room.chat me text
  where
    inRoom command = atomically do
      place <- readTVar client.place
      current <- readTVar hub.rooms
      forM_ (place >>= (`Map.lookup` current)) \var -> do
        refused <- update hub var (command client.ident)
        forM_ refused (send client . Refused)

-- * Rooms

-- | Move a client into a room, creating it if it doesn't exist. If the room
-- won't have them, nothing changes.
enterRoom :: Hub -> Client -> Text -> Text -> Bool -> IO ()
enterRoom hub client roomName player spectate = do
  seed <- randomIO :: IO Word32
  mask_ do
    created <- atomically do
      place <- readTVar client.place
      if place == Just roomName then pure Nothing else tryEnter seed
    forM_ created (void . startClock hub)
  where
    tryEnter seed = do
      existing <- Map.lookup roomName <$> readTVar hub.rooms
      var <- maybe (newTVar (Room.newRoom roomName seed)) pure existing
      room <- readTVar var
      let command = Room.join client.ident player spectate
      case Room.refusal command room of
        Just reason -> Nothing <$ send client (Refused reason)
        Nothing -> do
          exitRoom hub client
          writeTVar client.place (Just roomName)
          Outbox.clear client.outbox LobbyList
          send client (Joined roomName (toList room.chatLog))
          modifyTVar' hub.rooms (Map.insert roomName var)
          _ <- update hub var command
          pure if isNothing existing then Just var else Nothing

-- | Take a client out of the room they are in, if any.
exitRoom :: Hub -> Client -> STM ()
exitRoom hub client = do
  place <- readTVar client.place
  writeTVar client.place Nothing
  Outbox.clear client.outbox Frame
  forM_ place \roomName -> do
    existing <- Map.lookup roomName <$> readTVar hub.rooms
    forM_ existing \var -> do
      void (update hub var (Room.leave client.ident))
      room <- readTVar var
      when (Room.deserted room) $ modifyTVar' hub.rooms (Map.delete roomName)

returnToLobby :: Hub -> Client -> Maybe Text -> STM ()
returnToLobby hub client reason = do
  writeTVar client.place Nothing
  Outbox.clear client.outbox Frame
  send client (BackToLobby reason)
  relist hub

-- | Run a command on a room and deliver the signals it gives off.
update :: Hub -> TVar Room -> Act () -> STM (Maybe Room.Refusal)
update hub var command = do
  before <- readTVar var
  let (result, room, signals) = Room.perform command before
  writeTVar var $! room
  clients <- readTVar hub.clients
  let audience = mapMaybe (`Map.lookup` clients) (Room.humans room)
  forM_ signals \case
    Said line -> forM_ audience (`send` ChatSaid line)
    Evicted ident reason -> forM_ (Map.lookup ident clients) \client -> returnToLobby hub client (Just reason)
    Relisted -> relist hub
    Changed -> pure ()
  when (Changed `elem` signals) do
    -- Shared by the whole audience, so it is only encoded once.
    let frame = encode (State room)
    forM_ audience \client -> Outbox.put client.outbox Frame frame
  pure (either Just (const Nothing) result)

-- | The thread that makes time pass in a room. It sleeps while nobody is
-- playing and ends along with the room.
startClock :: Hub -> TVar Room -> IO (Async ())
startClock hub var = async (idle `catch` report)
  where
    idle = do
      over <- atomically do
        room <- readTVar var
        check (Room.running room || Room.deserted room)
        pure (Room.deserted room)
      unless over $ getMonotonicTimeNSec >>= play . addTick

    -- Ticks are scheduled from the previous one, so the clock doesn't drift.
    play due = do
      now <- getMonotonicTimeNSec
      when (due > now) $ threadDelay (fromIntegral ((due - now) `div` 1000))
      running <- atomically do
        room <- readTVar var
        let going = Room.running room && not (Room.deserted room)
        when going $ void (update hub var Room.tick)
        pure going
      if running then play (max now (addTick due)) else idle

    addTick t = t + fromIntegral Room.tickLength * 1_000_000

    report :: SomeException -> IO ()
    report problem = hPutStrLn stderr ("A room's clock stopped: " <> show problem)

-- * Messages

send :: Client -> ServerMessage -> STM ()
send client = Outbox.push client.outbox . encode

relist :: Hub -> STM ()
relist hub = void (tryPutTMVar hub.stale ())

-- | Wait until the list of rooms has changed, then send it to the lobby. Being
-- a separate thread, this never makes a game wait for a look at every room.
publishLobby :: Hub -> IO ()
publishLobby hub = do
  atomically (takeTMVar hub.stale)
  current <- readTVarIO hub.rooms >>= mapM readTVarIO . Map.elems
  let list = encode (Rooms (map summarise current))
  clients <- readTVarIO hub.clients
  forM_ clients \client -> atomically do
    place <- readTVar client.place
    when (isNothing place) $ Outbox.put client.outbox LobbyList list
