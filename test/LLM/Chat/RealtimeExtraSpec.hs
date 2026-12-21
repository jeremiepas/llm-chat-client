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
import LLM.Chat.RealtimeSpec (withServer)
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
