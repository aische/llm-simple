-- | The idle limit for streamed responses: how long one stream may go
-- without data before the attempt fails.
module LLM.Core.Internal.IdleTimeout
  ( defaultStreamIdleTimeoutMs,
    StreamIdleTimeout (..),
    streamIdleTimeoutMessage,
    withStreamIdleTimeout,
  )
where

import Control.Concurrent (forkIOWithUnmask, killThread, myThreadId, threadDelay, throwTo)
import Control.Exception
  ( Exception (..),
    asyncExceptionFromException,
    asyncExceptionToException,
    bracket,
    handleJust,
    throwIO,
    uninterruptibleMask_,
  )
import Control.Monad (guard)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Unique (Unique, newUnique)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)

-- | 10 minutes. Generous on purpose: a reasoning model streaming through an
-- OpenAI-compatible API can stay silent for minutes after its first chunk,
-- and a retry after partial output pays for the prompt again.
defaultStreamIdleTimeoutMs :: Int
defaultStreamIdleTimeoutMs = 10 * 60 * 1000

-- | A stream went longer than the limit (ms) without data.
newtype StreamIdleTimeout = StreamIdleTimeout Int
  deriving (Show)

instance Exception StreamIdleTimeout

-- | @no data from the stream for 600 s@ (or @… for 200 ms@).
streamIdleTimeoutMessage :: StreamIdleTimeout -> String
streamIdleTimeoutMessage (StreamIdleTimeout ms) =
  "no data from the stream for "
    <> if ms `mod` 1000 == 0 then show (ms `div` 1000) <> " s" else show ms <> " ms"

-- | Run a streaming call and throw t'StreamIdleTimeout' if it waits longer
-- than @ms@ for data at any one point.
--
-- @run@ receives @track@ and must wrap every read of the body in it.
-- Waiting counts from the start of the call until the first tracked read
-- returns (sending the request, the response headers, and any body the
-- HTTP library reads before handing over the reader), and then during each
-- tracked read. Time between reads (parsing, the caller's callbacks) does
-- not count.
--
-- Same structure as 'LLM.Core.Utils.withFirstEventTimeout': a watchdog
-- thread throws a unique asynchronous exception at the caller, which
-- interrupts a blocked read and closes the connection; it is then rethrown
-- as the synchronous t'StreamIdleTimeout'.
withStreamIdleTimeout :: Int -> ((IO r -> IO r) -> IO a) -> IO a
withStreamIdleTimeout ms run = do
  start <- getMonotonicTimeNSec
  -- Just t: waiting for data since t. Nothing: not waiting.
  waitingRef <- newIORef (Just start)
  caller <- myThreadId
  ex <- IdleExpired <$> newUnique
  let limitNs = fromIntegral (max 0 ms) * 1_000_000 :: Word64
      -- While not waiting, look again after a tenth of the limit, so a read
      -- that starts just after a look is caught at most 10% late.
      pollUs = max 1_000 (ms * 100)
      watchdog = forkIOWithUnmask $ \unmask -> unmask loop
      loop = do
        waiting <- readIORef waitingRef
        now <- getMonotonicTimeNSec
        case waiting of
          Just t
            | elapsed t now >= limitNs -> throwTo caller ex
            | otherwise -> do
                threadDelay (fromIntegral ((limitNs - elapsed t now) `div` 1000) + 1)
                loop
          Nothing -> threadDelay pollUs >> loop
      elapsed t now = if now > t then now - t else 0
      track readStep = do
        getMonotonicTimeNSec >>= writeIORef waitingRef . Just
        r <- readStep
        writeIORef waitingRef Nothing
        pure r
  handleJust
    (guard . (== ex))
    (\_ -> throwIO (StreamIdleTimeout ms))
    (bracket watchdog (uninterruptibleMask_ . killThread) (\_ -> run track))

newtype IdleExpired = IdleExpired Unique
  deriving (Eq)

instance Show IdleExpired where
  show _ = "<<stream idle timeout>>"

instance Exception IdleExpired where
  toException = asyncExceptionToException
  fromException = asyncExceptionFromException
