-- | Queuing what is to be written, so that nobody waits on a writer.
module OutboxSpec (spec) where

import Control.Concurrent (MVar, myThreadId, newEmptyMVar, putMVar, takeMVar, tryReadMVar)
import Control.Concurrent.Chan (Chan, newChan, readChan, writeChan)
import Control.Exception (finally, uninterruptibleMask_)
import Control.Monad (replicateM)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Outbox
import System.Timeout (timeout)
import Test.Hspec

-- | A failure, and not a hang, if the action never ends.
within :: IO a -> IO a
within action = timeout 5000000 action >>= maybe (fail "timed out") pure

-- | A writer which takes the first thing given to it and never finishes. It
-- says when it has started, and when it has been stopped.
data Stuck = Stuck
  { stuckWrite :: Int -> IO (),
    stuckStarted :: MVar (),
    stuckStopped :: MVar ()
  }

newStuck :: IO Stuck
newStuck = do
  started <- newEmptyMVar
  stopped <- newEmptyMVar
  never <- newEmptyMVar :: IO (MVar ())
  let write _ = (putMVar started () >> takeMVar never) `finally` putMVar stopped ()
  pure (Stuck write started stopped)

-- | Posts and then waits to be stopped.
postingForever :: [Int] -> Outbox Int -> IO ()
postingForever items box = do
  mapM_ (post box) items
  newEmptyMVar >>= takeMVar

spec :: Spec
spec = describe "an outbox" $ do
  it "writes in the order posted, on another thread" $ do
    written <- newChan :: IO (Chan (Int, Bool))
    caller <- myThreadId
    let write item = myThreadId >>= \writer -> writeChan written (item, writer /= caller)
    received <- within . withOutbox (QueueLimit 100) write $ \box -> do
      mapM_ (post box) [1 .. 100]
      replicateM 100 (readChan written)
    received `shouldBe` Just [(item, True) | item <- [1 .. 100]]

  it "has written everything once flushed" $ do
    written <- newIORef []
    let write item = modifyIORef' written (item :)
    within (withOutbox (QueueLimit 100) write (\box -> mapM_ (post box) [1 .. 100 :: Int] >> flush box >> readIORef written))
      `shouldReturn` Just (reverse [1 .. 100])

  it "takes as many as its limit without waiting for the writer" $ do
    stuck <- newStuck
    within (withOutbox (QueueLimit 3) (stuckWrite stuck) (\box -> mapM_ (post box) [1, 2, 3]))
      `shouldReturn` Just ()

  it "stops the action once something does not fit" $ do
    stuck <- newStuck
    within (withOutbox (QueueLimit 3) (stuckWrite stuck) (postingForever [1, 2, 3, 4]))
      `shouldReturn` Nothing

  -- As when another thread has something to say to one being given up on. The
  -- action holds off being stopped so that it can see the queue empty again.
  it "takes nothing after something has not fitted" $ do
    written <- newIORef []
    started <- newEmptyMVar
    go <- newEmptyMVar
    let write item = do
          if item == 1 then putMVar started () >> takeMVar go else pure ()
          modifyIORef' written (item :)
        use box = uninterruptibleMask_ $ do
          post box (1 :: Int)
          takeMVar started
          mapM_ (post box) [2, 3]
          putMVar go ()
          flush box
          post box 4
          flush box
    _ <- within (withOutbox (QueueLimit 2) write use)
    readIORef written `shouldReturn` [2, 1]

  it "has stopped its writer by the time the action's end is returned" $ do
    stuck <- newStuck
    _ <- within . withOutbox (QueueLimit 3) (stuckWrite stuck) $ \box ->
      post box 1 >> takeMVar (stuckStarted stuck)
    tryReadMVar (stuckStopped stuck) `shouldReturn` Just ()

  it "has stopped its writer by the time overflowing is returned" $ do
    stuck <- newStuck
    _ <- within . withOutbox (QueueLimit 1) (stuckWrite stuck) $ \box -> do
      post box 1
      takeMVar (stuckStarted stuck)
      postingForever [2] box
    tryReadMVar (stuckStopped stuck) `shouldReturn` Just ()
