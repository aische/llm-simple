module LLM.IdleTimeoutSpec (spec) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (try)
import Control.Monad (forM_, void)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import GHC.Clock (getMonotonicTimeNSec)
import LLM.Core.Abort (abort, newAbortSignal)
import LLM.Core.Internal.IdleTimeout (StreamIdleTimeout (..), streamIdleTimeoutMessage, withStreamIdleTimeout)
import LLM.Core.Utils (interruptOnAbort)
import System.Timeout (timeout)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

-- Timing: tests that expect the limit to fire use 200 ms and only bound
-- how late it fires loosely. Tests that expect it not to fire keep every
-- wait far below the limit (400 ms against 1.5 s), so a slow or busy CI
-- machine cannot push a wait over it.
spec :: Spec
spec = describe "stream idle timeout" $ do
  it "fails a read that blocks longer than the limit" $ do
    (r, ms) <- timed $ within $ try $ withStreamIdleTimeout 200 $ \track ->
      track (threadDelay 60_000_000)
    case r of
      Left (StreamIdleTimeout 200) -> pure ()
      other -> expectationFailure ("expected StreamIdleTimeout 200, got " <> show (void other))
    ms `shouldSatisfy` (>= 200)
    ms `shouldSatisfy` (< 5_000)

  it "counts the wait before the first read" $ do
    -- Sending the request and waiting for headers happen before the first
    -- tracked read; a stall there must count too.
    r <- within $ try $ withStreamIdleTimeout 200 $ \track -> do
      threadDelay 60_000_000
      track (pure ())
    case r of
      Left (StreamIdleTimeout _) -> pure ()
      Right () -> expectationFailure "expected StreamIdleTimeout"

  it "restarts the limit with every read" $ do
    -- Four reads of 400 ms each: 1.6 s in all, more than the 1.5 s limit,
    -- but each read well under it.
    reads' <- newIORef (0 :: Int)
    r <- within $ try @StreamIdleTimeout $ withStreamIdleTimeout 1_500 $ \track ->
      forM_ [1 .. 4 :: Int] $ \_ ->
        track (threadDelay 400_000 >> atomicModifyIORef' reads' (\n -> (n + 1, ())))
    case r of
      Right () -> readIORef reads' >>= (`shouldBe` 4)
      Left e -> expectationFailure ("expected success, got " <> show e)

  it "does not count time between reads" $ do
    -- The callback runs between reads; 1.2 s there is not idle time.
    r <- within $ try @StreamIdleTimeout $ withStreamIdleTimeout 500 $ \track -> do
      track (pure ())
      threadDelay 1_200_000
      track (pure ())
    case r of
      Right () -> pure ()
      Left e -> expectationFailure ("expected success, got " <> show e)

  it "still lets an abort interrupt a blocked read at once" $ do
    sig <- newAbortSignal
    void . forkIO $ threadDelay 100_000 >> abort sig
    (r, ms) <- timed $ within $ interruptOnAbort (Just sig) $ withStreamIdleTimeout 10_000 $ \track ->
      track (threadDelay 60_000_000)
    r `shouldBe` Nothing
    ms `shouldSatisfy` (< 5_000)

  it "describes the limit in seconds or milliseconds" $ do
    streamIdleTimeoutMessage (StreamIdleTimeout 600_000) `shouldBe` "no data from the stream for 600 s"
    streamIdleTimeoutMessage (StreamIdleTimeout 200) `shouldBe` "no data from the stream for 200 ms"

-- | Fail instead of hanging.
within :: IO a -> IO a
within act = timeout 10_000_000 act >>= maybe (fail "timed out: the idle limit did not fire") pure

-- | Run an action and return its result and how long it took, in ms.
timed :: IO a -> IO (a, Int)
timed act = do
  t0 <- getMonotonicTimeNSec
  a <- act
  t1 <- getMonotonicTimeNSec
  pure (a, fromIntegral ((t1 - t0) `div` 1_000_000))
