module LLM.HttpConfigSpec (spec) where

import Control.Concurrent (forkIO, killThread, newEmptyMVar, threadDelay, tryPutMVar)
import Control.Concurrent.MVar (takeMVar)
import Control.Exception (SomeException, bracket, finally, throwIO, try)
import Control.Monad (forever, void)
import Data.Aeson (Value, object)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Text qualified as T
import System.Timeout (timeout)
import LLM.Core.Internal.IdleTimeout (StreamIdleTimeout (..), withStreamIdleTimeout)
import LLM.Core.LLMProvider (LLMProvider (..), genericGenerateText, genericStreamText)
import LLM.Core.ProviderUtils (mkLenientConfig)
import LLM.Core.Types (ChatRequest (..), LLMError (..), LLMTextResult, pattern UserTurn)
import LLM.Core.Utils (withFirstEventTimeout)
import LLM.Generate.GenerateUtils (llmHooks)
import LLM.Generate.Logger (noHooks)
import LLM.Providers.Ollama (ollamaProviderWith)
import Network.HTTP.Client qualified as HC
import Network.HTTP.Req (POST (..), ReqBodyJson (..), http, ignoreResponse, port, req, runReq, (/:))
import Network.Socket qualified as N
import Network.Socket.ByteString qualified as NB
import Test.Hspec (Spec, beforeAll_, describe, expectationFailure, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "HTTP config" $ do
  it "sends a POST exactly once when the response times out" $ do
    posts <- newIORef (0 :: Int)
    -- Answer each request after 2 s; the client gives up after 100 ms.
    withSlowServer 2_000_000 (atomicModifyIORef' posts (\n -> (n + 1, ()))) $ \p -> do
      mgr <- HC.newManager HC.defaultManagerSettings {HC.managerResponseTimeout = HC.responseTimeoutMicro 100_000}
      r <-
        try $
          runReq (mkLenientConfig mgr) $
            req POST (http "127.0.0.1" /: "v1") (ReqBodyJson (object [] :: Value)) ignoreResponse (port p)
      case r of
        Left (_ :: SomeException) -> pure ()
        Right _ -> fail "expected the request to time out"
      readIORef posts >>= (`shouldBe` 1)

  describe "stream timing" $ beforeAll_ warmUpManager $ do
    -- req reads a body preview before handing over the reader; with its
    -- default of 1024 bytes, a small first event waited for more data.
    -- 'warmUpManager' first, so creating the shared TLS manager does not
    -- count towards the timeouts here (see "stream idle limit").
    it "delivers a small first event while the server stays silent" $ do
      -- One event under 1 KiB, then 5 s of silence with the connection open.
      withScriptedServer [(0, textEvent), (5_000_000, finishEvent <> "data: [DONE]\n\n")] $ \p -> do
        got <- newEmptyMVar
        tid <-
          forkIO . void $
            genericStreamText (ollamaProviderWith (http "127.0.0.1") (port p)) (llmHooks noHooks) request (\_ -> void (tryPutMVar got ()))
        r <- timeout 2_000_000 (takeMVar got) `finally` killThread tid
        r `shouldBe` Just ()

    it "does not hit the first-event timeout when a small event came in time" $
      -- First event at once, the rest after 1.5 s; first-event timeout 500 ms.
      withScriptedServer [(0, textEvent), (1_500_000, finishEvent <> "data: [DONE]\n\n")] $ \p -> do
        r <-
          within $
            withFirstEventTimeout
              (Just 500)
              (genericStreamText (ollamaProviderWith (http "127.0.0.1") (port p)) (llmHooks noHooks) request)
              (const (pure ()))
        case r of
          Right _ -> pure ()
          Left err -> expectationFailure ("expected a parsed stream, got " <> take 200 (show err))

  describe "stream idle limit" $ beforeAll_ warmUpManager $ do
    -- The limit in the library is 10 minutes; these run the same watchdog
    -- with short limits around a real provider stream. The first request
    -- of a process creates the shared TLS manager, which loads the system
    -- certificates (slow on macOS); 'warmUpManager' does that first, so
    -- the time does not count towards a limit here.
    it "fails a stream that goes silent after its first events" $
      withScriptedServer [(0, textEvent <> textEvent), (60_000_000, finishEvent)] $ \p -> do
        r <- within $ try $ idleStream 200 (ollamaProviderWith (http "127.0.0.1") (port p))
        case r of
          Left (StreamIdleTimeout 200) -> pure ()
          other -> expectationFailure ("expected StreamIdleTimeout, got " <> take 200 (show other))

    it "fails a stream whose body never starts" $
      -- Headers, then silence: req reads the first body chunk itself, before
      -- the parser's first read, so this wait must count too.
      withScriptedServer [(60_000_000, textEvent)] $ \p -> do
        r <- within $ try $ idleStream 200 (ollamaProviderWith (http "127.0.0.1") (port p))
        case r of
          Left (StreamIdleTimeout 200) -> pure ()
          other -> expectationFailure ("expected StreamIdleTimeout, got " <> take 200 (show other))

    it "lets a stream with short gaps finish" $
      -- Gaps of 400 ms, 1.6 s in all: more than the 1.5 s limit, but each
      -- gap well under it, even on a slow CI machine.
      withScriptedServer [(0, textEvent), (400_000, textEvent), (400_000, textEvent), (400_000, textEvent), (400_000, finishEvent <> "data: [DONE]\n\n")] $ \p -> do
        r <- within $ try @StreamIdleTimeout $ idleStream 1_500 (ollamaProviderWith (http "127.0.0.1") (port p))
        case r of
          Right (Right _) -> pure ()
          other -> expectationFailure ("expected a parsed stream, got " <> take 200 (show other))

    it "reports an idle stream as a retryable NetworkError" $ do
      let base = ollamaProviderWith (http "127.0.0.1") (port 1)
          p = base {openStream = \_ _ -> throwIO (StreamIdleTimeout 200)}
      r <- genericStreamText p (llmHooks noHooks) request (const (pure ()))
      case r of
        Left (NetworkError msg) -> msg `shouldBe` "no data from the stream for 200 ms"
        other -> expectationFailure ("expected NetworkError, got " <> take 200 (show other))

  describe "redirects" $ do
    -- Server A redirects to server B, a different origin. Following it
    -- would send B the request with all its headers, the API key included.
    it "does not follow a redirect of a non-streaming call" $
      withRedirectServers $ \pA postsA postsB -> do
        r <- within $ genericGenerateText (ollamaProviderWith (http "127.0.0.1") (port pA)) (llmHooks noHooks) request
        case r of
          Left (HttpError 307 _) -> pure ()
          other -> expectationFailure ("expected HttpError 307, got " <> take 200 (show other))
        readIORef postsA >>= (`shouldBe` 1)
        readIORef postsB >>= (`shouldBe` 0)

    it "does not follow a redirect of a stream" $
      withRedirectServers $ \pA postsA postsB -> do
        r <- within $ genericStreamText (ollamaProviderWith (http "127.0.0.1") (port pA)) (llmHooks noHooks) request (const (pure ()))
        case r of
          Left (HttpError 307 _) -> pure ()
          other -> expectationFailure ("expected HttpError 307, got " <> take 200 (show other))
        readIORef postsA >>= (`shouldBe` 1)
        readIORef postsB >>= (`shouldBe` 0)

  describe "response body limits" $ do
    it "cuts an endless error body and returns HttpError" $
      withEndlessServer "500 Internal Server Error" "" $ \p -> do
        r <- within $ genericGenerateText (ollamaProviderWith (http "127.0.0.1") (port p)) (llmHooks noHooks) request
        case r of
          Left (HttpError 500 body) -> do
            T.length body `shouldSatisfy` (<= 64 * 1024 + 3)
            T.takeEnd 3 body `shouldBe` "..."
          other -> expectationFailure ("expected HttpError 500, got " <> take 200 (show other))

    it "cuts an endless error body of a stream and returns HttpError" $
      withEndlessServer "503 Service Unavailable" "" $ \p -> do
        r <- within $ genericStreamText (ollamaProviderWith (http "127.0.0.1") (port p)) (llmHooks noHooks) request (const (pure ()))
        case r of
          Left (HttpError 503 body) -> T.length body `shouldSatisfy` (<= 64 * 1024 + 3)
          other -> expectationFailure ("expected HttpError 503, got " <> take 200 (show other))

    it "turns an endless 200 body into a ParseError" $
      withEndlessServer "200 OK" "" $ \p -> do
        r <- within $ genericGenerateText (ollamaProviderWith (http "127.0.0.1") (port p)) (llmHooks noHooks) request
        case r of
          Left (ParseError msg) -> T.unpack msg `shouldBe` "response body exceeds 33554432 bytes"
          other -> expectationFailure ("expected ParseError, got " <> take 200 (show other))

    it "turns an endless stream event into a ParseError" $
      withEndlessServer "200 OK" "data: " $ \p -> do
        r <- within $ genericStreamText (ollamaProviderWith (http "127.0.0.1") (port p)) (llmHooks noHooks) request (const (pure ()))
        case r of
          Left (ParseError msg) -> T.unpack msg `shouldBe` "response body exceeds 8388608 bytes"
          other -> expectationFailure ("expected ParseError, got " <> take 200 (show other))

  describe "stream total size" $ do
    it "turns an endless stream of small events into a ParseError" $
      withRepeatingServer "200 OK" "" (BS.concat (replicate 1000 textEvent)) $ \p -> do
        r <- within $ genericStreamText (ollamaProviderWith (http "127.0.0.1") (port p)) (llmHooks noHooks) request (const (pure ()))
        case r of
          Left (ParseError msg) -> T.unpack msg `shouldBe` "response body exceeds 33554432 bytes"
          other -> expectationFailure ("expected ParseError, got " <> take 200 (show other))

    it "parses a stream just under the total cap" $ do
      -- 31 comment lines of 1 MiB (each under the per-line cap), then a
      -- short reply: about 31 MiB in all.
      let padding = BS.concat (replicate 31 (": " <> BS.replicate (1024 * 1024) 0x70 <> "\n"))
          body = padding <> textEvent <> finishEvent <> "data: [DONE]\n\n"
      BS.length body `shouldSatisfy` (< 32 * 1024 * 1024)
      withFixedServer "200 OK" body $ \p -> do
        r <- within $ genericStreamText (ollamaProviderWith (http "127.0.0.1") (port p)) (llmHooks noHooks) request (const (pure ()))
        case r of
          Right _ -> pure ()
          Left err -> expectationFailure ("expected a parsed stream, got " <> take 200 (show err))

-- | One OpenAI-style stream event with a text delta, and the final one.
textEvent, finishEvent :: BS.ByteString
textEvent = "data: {\"choices\":[{\"index\":0,\"delta\":{\"content\":\"x\"},\"finish_reason\":null}]}\n\n"
finishEvent = "data: {\"choices\":[{\"index\":0,\"delta\":{},\"finish_reason\":\"stop\"}]}\n\n"

-- | Make one complete stream request, so the shared TLS manager exists.
warmUpManager :: IO ()
warmUpManager =
  withFixedServer "200 OK" (textEvent <> finishEvent <> "data: [DONE]\n\n") $ \p ->
    void $ within $ genericStreamText (ollamaProviderWith (http "127.0.0.1") (port p)) (llmHooks noHooks) request (const (pure ()))

-- | A provider stream for 'request' under the idle watchdog with the given
-- limit, wired as 'genericStreamText' wires it.
idleStream :: Int -> LLMProvider -> IO LLMTextResult
idleStream ms p =
  let body = p.buildBody True request
   in withStreamIdleTimeout ms $ \track ->
        p.openStream body (\readChunk -> p.parseStream body (track readChunk) (const (pure ())))

-- | Fail instead of hanging when a body is read without a bound.
within :: IO a -> IO a
within act = timeout 20_000_000 act >>= maybe (fail "timed out: the body was read without a bound") pure

request :: ChatRequest
request =
  ChatRequest
    { reqModel = "test",
      reqConversation = [UserTurn "hi"],
      reqSystem = Nothing,
      reqTools = [],
      reqMaxTokens = 10,
      reqTemperature = Nothing,
      reqThinking = Nothing
    }

-- | A TCP server on a free local port that answers every POST with the
-- given status line, then the prefix, then @x@ bytes until the client
-- hangs up.
withEndlessServer :: BS.ByteString -> BS.ByteString -> (Int -> IO a) -> IO a
withEndlessServer status prefix = withRepeatingServer status prefix (BS.replicate 65536 0x78)

-- | Like 'withEndlessServer', repeating the given chunk.
withRepeatingServer :: BS.ByteString -> BS.ByteString -> BS.ByteString -> (Int -> IO a) -> IO a
withRepeatingServer status prefix chunk =
  withServer $ \conn -> do
    NB.sendAll conn ("HTTP/1.1 " <> status <> "\r\nContent-Length: 1000000000000\r\n\r\n" <> prefix)
    -- Stops when the client closes the connection and a send fails.
    void (try @SomeException (forever (NB.sendAll conn chunk)))

-- | A TCP server on a free local port that answers every POST with the
-- given status line and body.
withFixedServer :: BS.ByteString -> BS.ByteString -> (Int -> IO a) -> IO a
withFixedServer status body =
  withServer $ \conn ->
    void . try @SomeException $
      NB.sendAll conn ("HTTP/1.1 " <> status <> "\r\nContent-Length: " <> BC.pack (show (BS.length body)) <> "\r\n\r\n" <> body)

-- | A TCP server on a free local port that answers every POST with a 200
-- stream: after each delay (microseconds) it sends the next piece, and it
-- closes the connection after the last one. The body has no length, so it
-- ends when the connection closes.
withScriptedServer :: [(Int, BS.ByteString)] -> (Int -> IO a) -> IO a
withScriptedServer pieces =
  withServer $ \conn ->
    void . try @SomeException $ do
      NB.sendAll conn "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nConnection: close\r\n\r\n"
      mapM_ (\(delay, bytes) -> threadDelay delay >> NB.sendAll conn bytes) pieces

-- | Two servers on free local ports: A answers every POST with a 307 to B,
-- and B with an empty 200. Passes A's port and the POST counts of A and B.
withRedirectServers :: (Int -> IORef Int -> IORef Int -> IO a) -> IO a
withRedirectServers action = do
  postsA <- newIORef (0 :: Int)
  postsB <- newIORef (0 :: Int)
  let count ref = atomicModifyIORef' ref (\n -> (n + 1, ()))
  withServer
    ( \conn -> do
        count postsB
        void . try @SomeException $ NB.sendAll conn "HTTP/1.1 200 OK\r\nContent-Length: 0\r\n\r\n"
    )
    $ \pB ->
      withServer
        ( \conn -> do
            count postsA
            void . try @SomeException $
              NB.sendAll conn ("HTTP/1.1 307 Temporary Redirect\r\nLocation: http://127.0.0.1:" <> BC.pack (show pB) <> "/api/chat\r\nContent-Length: 0\r\n\r\n")
        )
        (\pA -> action pA postsA postsB)

-- | A TCP server on a free local port that runs the handler for each POST.
withServer :: (N.Socket -> IO ()) -> (Int -> IO a) -> IO a
withServer handler action =
  bracket open N.close $ \sock -> do
    p <- fromIntegral <$> N.socketPort sock
    tid <- forkIO $ forever $ do
      (conn, _) <- N.accept sock
      void $ forkIO $ flip finally (N.close conn) $ do
        chunk <- NB.recv conn 4096
        if "POST" `BS.isPrefixOf` chunk then handler conn else pure ()
    action p `finally` killThread tid
  where
    open = do
      sock <- N.socket N.AF_INET N.Stream N.defaultProtocol
      N.bind sock (N.SockAddrInet 0 (N.tupleToHostAddress (127, 0, 0, 1)))
      N.listen sock 16
      pure sock

-- | A TCP server on a free local port that counts each request it receives
-- and answers it only after the given delay.
withSlowServer :: Int -> IO () -> (Int -> IO a) -> IO a
withSlowServer delay onRequest action =
  bracket open N.close $ \sock -> do
    p <- fromIntegral <$> N.socketPort sock
    tid <- forkIO $ forever $ do
      (conn, _) <- N.accept sock
      void $ forkIO $ flip finally (N.close conn) $ do
        chunk <- NB.recv conn 4096
        if "POST" `BS.isPrefixOf` chunk
          then do
            onRequest
            threadDelay delay
            NB.sendAll conn "HTTP/1.1 200 OK\r\nContent-Length: 0\r\n\r\n"
          else pure ()
    action p `finally` killThread tid
  where
    open = do
      sock <- N.socket N.AF_INET N.Stream N.defaultProtocol
      N.bind sock (N.SockAddrInet 0 (N.tupleToHostAddress (127, 0, 0, 1)))
      N.listen sock 16
      pure sock
