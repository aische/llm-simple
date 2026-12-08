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

spec :: Spec
spec = describe "stream idle timeout" $ do
  it "fails a read that blocks longer than the limit" $ do
    (r, ms) <- timed $ within $ try $ withStreamIdleTimeout 200 $ \track ->
      track (threadDelay 60_000_000)
    case r of
      Left (StreamIdleTimeout 200) -> pure ()
      other -> expectationFailure ("expected StreamIdleTimeout 200, got " <> show (void other))
    ms `shouldSatisfy` (>= 200)
    ms `shouldSatisfy` (< 1_500)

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
    -- Five reads of 120 ms each: 600 ms in all, each under the 200 ms limit.
    reads' <- newIORef (0 :: Int)
    r <- within $ try @StreamIdleTimeout $ withStreamIdleTimeout 200 $ \track ->
      forM_ [1 .. 5 :: Int] $ \_ ->
        track (threadDelay 120_000 >> atomicModifyIORef' reads' (\n -> (n + 1, ())))
    case r of
      Right () -> readIORef reads' >>= (`shouldBe` 5)
      Left e -> expectationFailure ("expected success, got " <> show e)

  it "does not count time between reads" $ do
    -- The callback runs between reads; 500 ms there is not idle time.
    r <- within $ try @StreamIdleTimeout $ withStreamIdleTimeout 200 $ \track -> do
      track (pure ())
      threadDelay 500_000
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
    ms `shouldSatisfy` (< 1_500)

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
