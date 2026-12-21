module LLM.Chat.VoiceCallSpec (spec) where

import Control.Concurrent.MVar (newEmptyMVar, putMVar)
import Data.String (fromString)
import Data.Text qualified as T
import LLM.Chat (Rejection (..))
import LLM.Chat.Client
import LLM.Chat.Decision
import LLM.Chat.Speech
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import LLM.Chat.FakeHttp
import Test.Hspec

spec :: Spec
spec = do
  fakeHttp
  decideCalls
  speechCalls

fakeHttp :: Spec
fakeHttp = describe "FakeHttp" $ do
  it "hands the request to the test and answers with the canned body" $
    withFakeHttp (jsonReply "{\"ok\":true}") $ \endpoint received -> do
      client <- newClient endpoint
      answer <- postChat client "{\"a\":1}"
      request <- received
      receivedMethod request `shouldBe` "POST"
      receivedPath request `shouldBe` "/v1/chat/completions"
      receivedBody request `shouldBe` "{\"a\":1}"
      lookup "content-type" (receivedHeaders request) `shouldBe` Just "application/json"
      fmap answerBody answer `shouldBe` Right "{\"ok\":true}"

  it "answers chunked, waiting on a variable between chunks" $ do
    gate <- newEmptyMVar
    let reply = Reply 200 [] (Chunked [Chunk "ab", WaitFor gate, Chunk "cd"])
    withFakeHttp reply $ \endpoint _ -> do
      client <- newClient endpoint
      putMVar gate ()
      answer <- postChat client "{}"
      fmap answerBody answer `shouldBe` Right "abcd"

asked :: DecisionRequest
asked = DecisionRequest "d1" (StateText "hi") [] [("q", Question "?" (Noul Nothing))]

failing :: Int -> String -> Reply
failing status message =
  Reply status [("Content-Type", "application/json")] (Whole (fromString ("{\"error\":{\"message\":\"" <> message <> "\"}}")))

decideCalls :: Spec
decideCalls = describe "decide" $ do
  it "reads a reply and posts to /v1/systemone" $
    withFakeHttp (jsonReply "{\"answers\":{\"q\":{\"type\":\"noul\",\"noul\":0.5}}}") $ \endpoint received -> do
      client <- newClient endpoint
      result <- decide client asked
      request <- received
      receivedPath request `shouldBe` "/v1/systemone"
      fmap (const ()) result `shouldBe` Right ()

  it "A decision too large for the batch is a typed failure" $
    withFakeHttp (failing 500 "input (274 tokens) is too large to process. increase the physical batch size (current batch size: 256)") $ \endpoint _ -> do
      client <- newClient endpoint
      result <- decide client asked
      either Just (const Nothing) result `shouldBe` Just (CallPromptTooLarge (Just 274) (Just 256))

  it "The question-and-options variant is recognised" $
    withFakeHttp (failing 400 "the question and its options (300 tokens) are too large to process. increase the batch size (current batch size: 256)") $ \endpoint _ -> do
      client <- newClient endpoint
      result <- decide client asked
      either Just (const Nothing) result `shouldBe` Just (CallPromptTooLarge (Just 300) (Just 256))

  it "A refused key leaves no secret in the failure" $
    withFakeHttp (failing 401 "bad key sk-secret at 127.0.0.1") $ \endpoint _ -> do
      client <- newClient endpoint {endpointApiKey = Just "sk-secret"}
      result <- decide client asked
      case result of
        Left failure@(CallRefused 401 RejectedCredentials _) -> do
          show failure `shouldSatisfy` (not . ("sk-secret" `T.isInfixOf`) . T.pack)
          show failure `shouldSatisfy` (not . ("127.0.0.1" `T.isInfixOf`) . T.pack)
        other -> expectationFailure (show (fmap (const ()) other))

  it "A 200 answer that is not JSON is a CallBadAnswer" $
    withFakeHttp (Reply 200 [] (Whole "not json")) $ \endpoint _ -> do
      client <- newClient endpoint
      result <- decide client asked
      case result of
        Left (CallBadAnswer _) -> pure ()
        other -> expectationFailure (show (fmap (const ()) other))

audioReply :: BS.ByteString -> BS.ByteString -> Reply
audioReply contentType body = Reply 200 [("Content-Type", contentType)] (Whole body)

speechCalls :: Spec
speechCalls = describe "synthesizeSpeech" $ do
  let request = (defaultSpeechRequest "audio" "Bonjour") {speechResponseFormat = Just "pcm"}
  it "A pcm answer takes its rate from the content type" $
    withFakeHttp (audioReply "audio/pcm;rate=24000;encoding=float;bits=32" (BS.pack [1 .. 8])) $ \endpoint received -> do
      client <- newClient endpoint
      result <- synthesizeSpeech client request
      received >>= \r -> receivedPath r `shouldBe` "/tts"
      result `shouldBe` Right (SpeechAudio (SampleFormat PcmF32LE 24000 1) (BS.pack [1 .. 8]))

  it "A streamed WAV header is removed and read" $ do
    let header =
          BC.pack "RIFF" <> BS.replicate 4 255 <> BC.pack "WAVE" <> BC.pack "fmt " <> BS.pack [16, 0, 0, 0, 1, 0, 1, 0]
            <> BS.pack [0xC0, 0x5D, 0, 0, 0x80, 0xBB, 0, 0, 2, 0, 16, 0] <> BC.pack "data" <> BS.replicate 4 255
    BS.length header `shouldBe` 44
    withFakeHttp (audioReply "audio/wav" (header <> BS.pack [1 .. 6])) $ \endpoint _ -> do
      client <- newClient endpoint
      result <- synthesizeSpeech client request
      result `shouldBe` Right (SpeechAudio (SampleFormat PcmS16LE 24000 1) (BS.pack [1 .. 6]))

  it "Audio that contains the host's bytes is not altered" $ do
    let samples = BC.pack "ab127.0.0.1cd"
    withFakeHttp (audioReply "audio/pcm;rate=24000" samples) $ \endpoint _ -> do
      client <- newClient endpoint
      result <- synthesizeSpeech client request
      fmap speechAudioSamples result `shouldBe` Right samples

  it "gives CallBadAnswer for audio/ogg" $
    withFakeHttp (audioReply "audio/ogg" "OggS") $ \endpoint _ -> do
      client <- newClient endpoint
      result <- synthesizeSpeech client request
      case result of
        Left (CallBadAnswer _) -> pure ()
        other -> expectationFailure (show other)
