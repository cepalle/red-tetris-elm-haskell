-- | What is waiting to be sent to one client.
--
-- Messages that must all arrive are queued. Pictures of the current situation
-- only matter until the next one, so each kind has a slot holding the latest:
-- a slow connection skips frames instead of falling behind.
module RedTetris.Outbox
  ( Outbox
  , Slot (..)
  , clear
  , new
  , next
  , push
  , put
  ) where

import Control.Applicative ((<|>))
import Control.Concurrent.STM
import Control.Monad (unless)
import Data.ByteString.Lazy (ByteString)

data Outbox = Outbox
  { queue :: TBQueue ByteString
  , frame :: TMVar ByteString
  , lobby :: TMVar ByteString
  }

data Slot = Frame | LobbyList

new :: STM Outbox
new = Outbox <$> newTBQueue 256 <*> newEmptyTMVar <*> newEmptyTMVar

slot :: Slot -> Outbox -> TMVar ByteString
slot = \case
  Frame -> (.frame)
  LobbyList -> (.lobby)

-- | Queue a message. A client that is hundreds of messages behind isn't
-- reading any more, so for them it is dropped rather than kept in memory.
push :: Outbox -> ByteString -> STM ()
push outbox bytes = do
  full <- isFullTBQueue outbox.queue
  unless full $ writeTBQueue outbox.queue bytes

-- | Replace the contents of a slot.
put :: Outbox -> Slot -> ByteString -> STM ()
put outbox which = writeTMVar (slot which outbox)

clear :: Outbox -> Slot -> STM ()
clear outbox which = () <$ tryTakeTMVar (slot which outbox)

-- | The next message to send, waiting for one if necessary.
next :: Outbox -> STM ByteString
next outbox = readTBQueue outbox.queue <|> takeTMVar outbox.frame <|> takeTMVar outbox.lobby
