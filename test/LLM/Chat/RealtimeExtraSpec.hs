module LLM.Chat.RealtimeExtraSpec (spec) where

import Control.Concurrent.Chan (newChan, readChan, writeChan)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, try)
import Control.Monad (forever, void)
import System.Timeout (timeout)
import Data.Aeson (Object, Value (..), decode, object, (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T
import LLM.Chat.Realtime
import LLM.Chat.Realtime.Event
import LLM.Chat.Client (Endpoint (..))
import LLM.Chat.Client qualified
import LLM.Chat.RealtimeSpec (withServer)
import Network.Socket qualified as N
import Network.Socket.ByteString (recv)
import Data.ByteString qualified as BS
import Control.Concurrent (forkIO, threadDelay)
import GHC.Clock (getMonotonicTime)
import Network.WebSockets qualified as WS
import Test.Hspec

-- A server that accepts one session and hands the first text frame it gets to the test.
firstFrame :: (Session -> IO a) -> IO (a, Maybe Value)
firstFrame act = do
  frame <- newEmptyMVar
  let handler pc = do
        conn <- WS.acceptRequest pc
        message <- WS.receiveData conn :: IO LBS.ByteString
        putMVar frame message
  withServer handler $ \endpoint -> do
    result <- withRealtime endpoint "m" act
    seen <- takeMVar frame
    case result of
      Left failure -> expectationFailure (show failure) >> fail "no session"
      Right value -> pure (value, decode seen)

spec :: Spec
spec = do
  responses
  rawFrames
  handshake
  closing

responses :: Spec
responses = describe "response configuration" $ do
  it "Mixed text and audio with a token cap" $ do
    (_, seen) <-
      firstFrame $ \session ->
        requestResponseWith session defaultResponseConfig {responseOutputModalities = Just ["text", "audio"], responseMaxOutputTokens = Just (MaxOutputTokens 60)}
    seen
      `shouldBe` Just (object ["type" .= ("response.create" :: T.Text), "response" .= object ["output_modalities" .= (["text", "audio"] :: [T.Text]), "max_output_tokens" .= (60 :: Int)]])

  it "The free object reaches a response field the library does not model" $ do
    let extra = case decode "{\"conversation\":\"none\",\"metadata\":{\"purpose\":\"notice\"}}" of
          Just (Object o) -> o
          _ -> KM.empty :: Object
    responseObject defaultResponseConfig {responseExtra = extra} `shouldBe` extra

rawFrames :: Spec
rawFrames = describe "raw frames" $ do
  it "A raw frame is returned as sent" $ do
    let frame = "{\"type\":\"response.output_audio.delta\"}" :: LBS.ByteString
        handler pc = do
          conn <- WS.acceptRequest pc
          WS.sendTextData conn frame
          WS.sendTextData conn frame
          void (try @SomeException (forever (WS.receiveDataMessage conn)))
    result <- withServer handler $ \endpoint ->
      withRealtime endpoint "m" $ \session -> (,) <$> receiveRawFrame session <*> receiveRawFrame session
    result `shouldBe` Right (Right frame, Right frame)

  it "A raw client event is sent as it is, and one without a type is refused" $ do
    frames <- newChan
    let handler pc = do
          conn <- WS.acceptRequest pc
          void (try @SomeException (forever (WS.receiveData conn >>= writeChan frames . (decode :: LBS.ByteString -> Maybe Value))))
        withType = KM.fromList ["type" .= ("transcription_session.update" :: T.Text), "session" .= object []]
        withoutType = KM.fromList ["session" .= object []]
    withServer handler $ \endpoint -> do
      Right (first, second) <- withRealtime endpoint "m" $ \session -> (,) <$> sendRawEvent session withType <*> sendRawEvent session withoutType
      first `shouldBe` Right ()
      second `shouldSatisfy` either (const True) (const False)
      timeout 5000000 (readChan frames) `shouldReturn` Just (Just (Object withType))
      timeout 300000 (readChan frames) `shouldReturn` Nothing

handshake :: Spec
handshake = describe "openRealtime timeout" $
  it "A handshake that never completes is abandoned" $ do
    closed <- newEmptyMVar
    sock <- N.socket N.AF_INET N.Stream N.defaultProtocol
    N.bind sock (N.SockAddrInet 0 (N.tupleToHostAddress (127, 0, 0, 1)))
    N.listen sock 1
    port <- N.socketPort sock
    _ <- forkIO $ do
      (conn, _) <- N.accept sock
      let drain = recv conn 4096 >>= \bytes -> if BS.null bytes then putMVar closed () else drain
      drain
    let endpoint = (LLM.Chat.Client.defaultEndpoint ("http://127.0.0.1:" <> T.pack (show port))) {endpointTimeoutSeconds = 1, endpointApiKey = Just "sk-secret"}
    start <- getMonotonicTime
    result <- openRealtime endpoint "m"
    end <- getMonotonicTime
    realtimeOf result `shouldSatisfy` \case
      Left (RealtimeConnectionFailed text) -> "1 seconds" `T.isInfixOf` text && not ("sk-secret" `T.isInfixOf` text) && not ("127.0.0.1" `T.isInfixOf` text)
      _ -> False
    (end - start) `shouldSatisfy` (< 3)
    timeout 3000000 (takeMVar closed) `shouldReturn` Just ()
    N.close sock
  where
    realtimeOf = either Left (const (Right ()))

closing :: Spec
closing = describe "closeRealtime" $
  it "Closing does not wait for a stuck send" $ do
    stuck <- newEmptyMVar
    result <- newEmptyMVar
    let handler pc = WS.acceptRequest pc >>= \_ -> takeMVar stuck
    withServer handler $ \endpoint -> do
      Right session <- openRealtime endpoint "m"
      _ <- forkIO $ do
        let loop = appendAudio session (BS.replicate 65536 0) >>= either (putMVar result) (const loop)
        loop
      threadDelay 500000
      timeout 3000000 (closeRealtime session) `shouldReturn` Just ()
      blocked <- timeout 3000000 (takeMVar result)
      blocked `shouldSatisfy` (/= Nothing)
      putMVar stuck ()
