-- | A bounded queue of things to be written, with a writer of its own, so that
-- whoever has something to say never waits for the one it is said to.
module Outbox (Outbox, QueueLimit (..), flush, post, withOutbox) where

import Control.Concurrent.Async (race)
import Control.Concurrent.STM
import Control.Monad (forever, unless, void)
import Data.Void (Void, absurd)
import Numeric.Natural (Natural)

-- | The most that may be waiting to be written, including what is being
-- written now.
newtype QueueLimit = QueueLimit Natural
  deriving (Eq, Show)

data Outbox a = Outbox
  { waiting :: TBQueue a,
    -- | Set for good once something has not fitted.
    overflowed :: TVar Bool
  }

-- | Queues something to be written, in the order posted. It never blocks. Once
-- anything has not fitted, nothing more is taken, so that what is written never
-- has a gap in it.
post :: Outbox a -> a -> IO ()
post box item = atomically $ do
  lost <- readTVar (overflowed box)
  unless lost $ do
    full <- isFullTBQueue (waiting box)
    if full
      then writeTVar (overflowed box) True
      else writeTBQueue (waiting box) item

-- | Waits until everything posted has been written.
flush :: Outbox a -> IO ()
flush box = atomically (isEmptyTBQueue (waiting box) >>= check)

-- | Runs the action with an outbox which is written out on another thread. The
-- action is stopped if the outbox overflows, which gives `Nothing`. The writer
-- has stopped by the time this returns, however it returns.
withOutbox :: QueueLimit -> (a -> IO ()) -> (Outbox a -> IO b) -> IO (Maybe b)
withOutbox (QueueLimit limit) write use = do
  box <- Outbox <$> newTBQueueIO limit <*> newTVarIO False
  either absurd (either (const Nothing) Just)
    <$> race (writing box :: IO Void) (race (overflow box) (use box))
  where
    overflow box = atomically (readTVar (overflowed box) >>= check)

    -- An item stays in the queue until it is written, for `flush` to see.
    writing box = forever $ do
      atomically (peekTBQueue (waiting box)) >>= write
      void (atomically (readTBQueue (waiting box)))
