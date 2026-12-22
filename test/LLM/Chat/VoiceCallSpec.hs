module LLM.Chat.VoiceCallSpec (spec) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar)
import Control.Exception (ErrorCall (..), throwIO)
import Control.Monad (void)
import Data.Aeson.KeyMap qualified as KM
import Data.IORef (modifyIORef', newIORef, readIORef)
import System.Timeout (timeout)
import Data.String (fromString)
import Data.Text qualified as T
import LLM.Chat (Rejection (..))
import LLM.Chat.Client
import LLM.Chat.Decision
import LLM.Chat.Speech
import LLM.Chat.Router
import LLM.Chat.Transcription
import Network.Socket qualified as N
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import LLM.Chat.FakeHttp
import Test.Hspec

spec :: Spec
spec = do
  it "the README voice example compiles" (readmeVoice `seq` (pure () :: IO ()))
  fakeHttp
  decideCalls
  speechCalls
  speechStreams
  transcribeCalls
  propsCalls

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

pcmType :: BS.ByteString
pcmType = "audio/pcm;rate=24000;encoding=float;bits=32"

speechStreams :: Spec
speechStreams = describe "streamSpeech" $ do
  let request = (defaultSpeechRequest "audio" "Bonjour") {speechResponseFormat = Just "pcm", speechStream = Just True}
  it "Chunks arrive before the answer ends" $ do
    gate <- newEmptyMVar
    let reply = Reply 200 [("Content-Type", pcmType)] (Chunked [Chunk (BS.replicate 4000 1), WaitFor gate, Chunk (BS.replicate 400 2)])
    withFakeHttp reply $ \endpoint _ -> do
      client <- newClient endpoint
      total <- newIORef (0 :: Int)
      first <- newIORef True
      result <- timeout 5000000 $ streamSpeech client request $ \format chunk -> do
        format `shouldBe` SampleFormat PcmF32LE 24000 1
        modifyIORef' total (+ BS.length chunk)
        isFirst <- readIORef first
        if isFirst then putMVar gate () else pure ()
        modifyIORef' first (const False)
      result `shouldBe` Just (Right ())
      readIORef total >>= (`shouldBe` 4400)

  it "A sample split across network chunks is held" $ do
    g1 <- newEmptyMVar
    g2 <- newEmptyMVar
    let reply = Reply 200 [("Content-Type", pcmType)] (Chunked [Chunk (BS.pack [1, 2, 3]), WaitFor g1, Chunk (BS.pack [4, 5, 6, 7, 8]), WaitFor g2, Chunk (BS.pack [9, 10, 11, 12])])
    withFakeHttp reply $ \endpoint _ -> do
      client <- newClient endpoint
      void (forkIO (threadDelay 50000 >> putMVar g1 () >> threadDelay 50000 >> putMVar g2 ()))
      seen <- newIORef []
      result <- timeout 5000000 $ streamSpeech client request $ \_ chunk -> modifyIORef' seen (chunk :)
      result `shouldBe` Just (Right ())
      chunks <- reverse <$> readIORef seen
      all ((== 0) . (`mod` 4) . BS.length) chunks `shouldBe` True
      BS.concat chunks `shouldBe` BS.pack [1 .. 12]

  it "closes the response and rethrows when the body of the bracket throws" $ do
    gate <- newEmptyMVar
    withFakeHttp (Reply 200 [("Content-Type", pcmType)] (Chunked [Chunk (BS.replicate 8 1), WaitFor gate])) $ \endpoint _ -> do
      client <- newClient endpoint
      timeout 5000000 (withSpeechStream client request (\_ -> throwIO (ErrorCall "boom") :: IO ()))
        `shouldThrow` errorCall "boom"

transcribeCalls :: Spec
transcribeCalls = describe "transcribe" $ do
  let request = (defaultTranscriptionRequest "audio" (BS.pack [1, 2, 3])) {transcribeLanguage = Just "fr"}
  it "The multipart body carries the fields" $
    withFakeHttp (jsonReply "{\"text\":\"Bonjour\"}") $ \endpoint received -> do
      client <- newClient endpoint
      result <- transcribe client request
      sent <- received
      receivedPath sent `shouldBe` "/v1/audio/transcriptions"
      lookup "content-type" (receivedHeaders sent) `shouldSatisfy` maybe False (BS.isPrefixOf "multipart/form-data")
      let body = receivedBody sent
          has needle = BS.isInfixOf needle body
      has "name=\"model\"\r\n\r\naudio" `shouldBe` True
      has "name=\"language\"\r\n\r\nfr" `shouldBe` True
      has "name=\"response_format\"\r\n\r\njson" `shouldBe` True
      has "name=\"file\"; filename=\"a.wav\"" `shouldBe` True
      has "Content-Type: audio/wav\r\n\r\n\1\2\3\r\n" `shouldBe` True
      fmap transcribedText result `shouldBe` Right "Bonjour"

  it "Nothing listening is an endpoint failure" $ do
    sock <- N.socket N.AF_INET N.Stream N.defaultProtocol
    N.bind sock (N.SockAddrInet 0 (N.tupleToHostAddress (127, 0, 0, 1)))
    port <- N.socketPort sock
    N.close sock
    client <- newClient (defaultEndpoint ("http://127.0.0.1:" <> T.pack (show port)))
    result <- transcribe client request
    case result of
      Left (CallEndpoint (EndpointDown _)) -> pure ()
      other -> expectationFailure (show (fmap (const ()) other))

  it "a 400 about the response format is a CallRefused 400 with the message" $
    withFakeHttp (failing 400 "Only 'json' response_format is supported") $ \endpoint _ -> do
      client <- newClient endpoint
      result <- transcribe client request {transcribeResponseFormat = Just "text"}
      case result of
        Left (CallRefused 400 _ message) -> message `shouldSatisfy` T.isInfixOf "Only 'json' response_format is supported"
        other -> expectationFailure (show (fmap (const ()) other))

-- The voice example of the README, kept here so that it is compiled (it is not run: it needs a
-- server). Keep it in sync with the README block.
readmeVoice :: IO ()
readmeVoice = do
  client <- newClient (defaultEndpoint "http://127.0.0.1:8080/v1")

  decided <-
    decide client $
      DecisionRequest
        "d1"
        (StateText "User said: hello")
        []
        [("route", Question "Which action?" (ChoiceOf [("answer_directly", Just "Small talk"), ("stop_task", Nothing)]))]
  either print (print . decisionAnswers) decided

  streamed <- streamSpeech client (defaultSpeechRequest "audio" "Bonjour") $ \format chunk ->
    play format (float32ToPcm16 chunk)
  either print pure streamed

  audio <- BS.readFile "a.wav"
  heard <- transcribe client (defaultTranscriptionRequest "audio" audio)
  either print print heard

  models <- listRouterModels client
  either print (mapM_ print) models

play :: SampleFormat -> BS.ByteString -> IO ()
play _ _ = pure ()

propsCalls :: Spec
propsCalls = describe "fetchServerProps" $ do
  let voicesOf = fmap serverVoices
      ask model body = withFakeHttp (jsonReply body) $ \endpoint received -> do
        client <- newClient endpoint {endpointBaseUrl = endpointBaseUrl endpoint <> "/v1"}
        result <- fetchServerProps client model
        sent <- received
        pure (sent, result)
  it "reads the listed voices, at the root, without a query when no model is given" $ do
    (sent, result) <- ask Nothing "{\"voices\":[\"female\",\"male\"],\"n_ctx\":4096}"
    (receivedMethod sent, receivedPath sent) `shouldBe` ("GET", "/props")
    voicesOf result `shouldBe` Right ["female", "male"]
  it "gives no voice when the key is missing" $ do
    (_, result) <- ask Nothing "{\"n_ctx\":4096}"
    voicesOf result `shouldBe` Right []
  it "gives no voice for an empty list" $ do
    (_, result) <- ask Nothing "{\"voices\":[]}"
    voicesOf result `shouldBe` Right []
  it "ignores unknown fields but keeps them in the object" $ do
    (_, result) <- ask Nothing "{\"voices\":[\"a\"],\"extra\":{\"x\":1}}"
    voicesOf result `shouldBe` Right ["a"]
    fmap (KM.member "extra" . serverPropsObject) result `shouldBe` Right True
  it "sends the model name as a query parameter, percent-encoded" $ do
    (plain, _) <- ask (Just "tts") "{}"
    receivedPath plain `shouldBe` "/props?model=tts"
    (odd', _) <- ask (Just "org/a b&c") "{}"
    receivedPath odd' `shouldBe` "/props?model=org%2Fa%20b%26c"
  it "an answer that is not an object is a CallBadAnswer" $ do
    (_, result) <- ask Nothing "[1]"
    case result of
      Left (CallBadAnswer _) -> pure ()
      other -> expectationFailure (show other)
  it "a non-200 answer is a CallRefused" $
    withFakeHttp (failing 404 "no props") $ \endpoint _ -> do
      client <- newClient endpoint
      result <- fetchServerProps client Nothing
      case result of
        Left (CallRefused 404 _ message) -> message `shouldSatisfy` T.isInfixOf "no props"
        other -> expectationFailure (show other)
  it "nothing listening is an endpoint failure" $ do
    sock <- N.socket N.AF_INET N.Stream N.defaultProtocol
    N.bind sock (N.SockAddrInet 0 (N.tupleToHostAddress (127, 0, 0, 1)))
    port <- N.socketPort sock
    N.close sock
    client <- newClient (defaultEndpoint ("http://127.0.0.1:" <> T.pack (show port)))
    result <- fetchServerProps client Nothing
    case result of
      Left (CallEndpoint (EndpointDown _)) -> pure ()
      other -> expectationFailure (show other)
  it "a refused key leaves no secret in the failure" $
    withFakeHttp (failing 401 "bad key sk-secret at 127.0.0.1") $ \endpoint _ -> do
      client <- newClient endpoint {endpointApiKey = Just "sk-secret"}
      result <- fetchServerProps client Nothing
      case result of
        Left failure@(CallRefused 401 RejectedCredentials _) -> do
          show failure `shouldSatisfy` (not . ("sk-secret" `T.isInfixOf`) . T.pack)
          show failure `shouldSatisfy` (not . ("127.0.0.1" `T.isInfixOf`) . T.pack)
        other -> expectationFailure (show other)
