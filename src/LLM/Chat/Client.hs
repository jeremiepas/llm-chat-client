-- | The HTTP transport for "LLM.Chat" and "LLM.Chat.Embedding".
--
-- A 'Client' owns one connection manager and one 'Endpoint'. Requests are
-- sent only to that endpoint. Response headers and bodies are searched for
-- the API key and for the parts of the endpoint address and those values are
-- replaced before they are returned. A connection failure is described by
-- its kind, never by the text of the exception, which can name the host.
--
-- The voice calls ('decide', 'synthesizeSpeech', 'withSpeechStream', 'streamSpeech', 'transcribe')
-- talk to a llama.cpp server of build b12129 and report every failure as a 'CallFailure'. A LiteLLM
-- proxy passes decisions without files and transcription with @response_format=json@; it does not
-- pass @\/tts@, decision files or router management.
--
-- An 'Endpoint' is also what the Realtime client (@LLM.Chat.Realtime@) opens
-- a WebSocket session on: it derives the @ws@ or @wss@ address from the same
-- base address, sends the same key and extra headers, and gives a failure
-- that holds neither the key nor the host.
module LLM.Chat.Client
  ( -- * Endpoints
    Endpoint (..)
  , defaultEndpoint
  , Client
  , newClient
  , chatCompletionsUrl
  , embeddingsUrl
  , systemoneUrl
  , transcriptionsUrl
  , rootUrl
  , ttsUrl
  , routerUrl
    -- * One request
  , HttpAnswer (..)
  , EndpointFailure (..)
  , CallFailure (..)
  , callPromptTooLarge
  , postChat
  , postEmbeddings
    -- * Parsed requests
  , chatCompletion
  , chatCompletionWith
  , streamChatCompletion
  , createEmbeddings
    -- * Voice calls
  , decide
  , synthesizeSpeech
  , fetchServerProps
  , transcribe
  , SpeechStream
  , withSpeechStream
  , speechStreamFormat
  , readSpeechChunk
  , streamSpeech
    -- * Redaction
  , redact
  , endpointSecrets
  ) where

import Data.Aeson (eitherDecode)
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Network.HTTP.Types.URI (urlEncode)
import Control.Exception (try)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Network.HTTP.Client (HttpException)
import Data.ByteString.Lazy qualified as LBS
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import LLM.Chat (ModelRequest, Reply, errorMessage, parseReply, scrubAddresses)
import LLM.Chat qualified as Chat
import LLM.Chat.Decision (DecisionReply, DecisionRequest, decisionRequestBody, parseDecisionReply)
import LLM.Chat.Speech
  ( SampleEncoding (..)
  , SampleFormat (..)
  , SpeechAudio (..)
  , ServerProps
  , SpeechRequest
  , parseServerProps
  , sampleFormatFromContentType
  , speechRequestBody
  , stripWavHeader
  )
import LLM.Chat.Transcription
  ( TranscriptionReply
  , TranscriptionRequest (..)
  , parseTranscriptionReply
  , transcriptionParts
  )
import LLM.Chat.Embedding
  ( EmbeddingReply
  , EmbeddingRequest (..)
  , embeddingRequestBody
  , parseEmbeddingReply
  )
import LLM.Chat.Client.Internal
import LLM.Chat.Stream
  ( Delta
  , Frame (..)
  , StreamControl (..)
  , StreamFailure (..)
  , Streamed (..)
  , applyDelta
  , applyFrame
  , assemblyReply
  , emptyAssembly
  , emptySse
  , feedSse
  , finishAssembly
  , finishSse
  , readFrame
  )
import System.Timeout (timeout)

-- | Where a chat completion is asked for, from the address of an endpoint.
-- An address that already ends with @\/v1@ is not given it twice. The
-- Realtime client follows the same rule for @\/v1\/realtime@.
chatCompletionsUrl :: Text -> Text
chatCompletionsUrl address = joinPath "chat/completions" address

-- | Where embeddings are asked for, from the address of an endpoint. An
-- address that already ends with @\/v1@ is not given it twice.
embeddingsUrl :: Text -> Text
embeddingsUrl address = joinPath "embeddings" address

-- | Where a decision is asked for (@\/v1\/systemone@), from the address of an endpoint. An address
-- that already ends with @\/v1@ is not given it twice.
systemoneUrl :: Text -> Text
systemoneUrl address = joinPath "systemone" address

-- | Where a transcription is asked for (@\/v1\/audio\/transcriptions@), from the address of an
-- endpoint. An address that already ends with @\/v1@ is not given it twice.
transcriptionsUrl :: Text -> Text
transcriptionsUrl address = joinPath "audio/transcriptions" address

-- | The address of an endpoint without its trailing slashes and without one trailing @\/v1@: the
-- root of a llama.cpp server, which serves @\/tts@ and @\/models@ there.
rootUrl :: Text -> Text
rootUrl address = fromMaybe base (T.stripSuffix "/v1" base)
  where
    base = T.dropWhileEnd (== '/') (T.strip address)

-- | Where speech is asked for (@\/tts@, at the root of the server), from the address of an endpoint.
ttsUrl :: Text -> Text
ttsUrl address = rootUrl address <> "/tts"

-- | A router address at the root of the server: @routerUrl \"\"@ is @\/models@ and
-- @routerUrl \"load\"@ is @\/models\/load@.
routerUrl :: Text -> Text -> Text
routerUrl action address
  | T.null action = rootUrl address <> "/models"
  | otherwise = rootUrl address <> "/models/" <> action

joinPath :: Text -> Text -> Text
joinPath suffix address
  | "/v1" `T.isSuffixOf` base = base <> "/" <> suffix
  | otherwise = base <> "/v1/" <> suffix
  where
    base = T.dropWhileEnd (== '/') (T.strip address)

-- | Send one chat completion body and return the raw answer.
postChat :: Client -> LBS.ByteString -> IO (Either EndpointFailure HttpAnswer)
postChat client body = postWith chatCompletionsUrl client body

-- | Send one embedding body and return the raw answer.
postEmbeddings :: Client -> LBS.ByteString -> IO (Either EndpointFailure HttpAnswer)
postEmbeddings client body = postWith embeddingsUrl client body

-- | Send a request and read a chat completion from the answer.
chatCompletion :: Client -> ModelRequest -> IO (Either Text Reply)
chatCompletion = chatCompletionWith Chat.defaultRequestOptions

-- | 'chatCompletion' with the given 'Chat.RequestOptions' (tool choice,
-- parallel tool calls, response format).
--
-- @
-- chatCompletionWith
--   defaultRequestOptions {optionsResponseFormat = Just ResponseJsonObject}
--   client
--   request
-- @
chatCompletionWith :: Chat.RequestOptions -> Client -> ModelRequest -> IO (Either Text Reply)
chatCompletionWith options client request = do
  result <- postChat client (Chat.requestBodyWith options request)
  pure $ case result of
    Left failure -> Left (failureText failure)
    Right answer -> readChatAnswer answer

-- | Ask for a streamed chat completion and hand every delta (content,
-- reasoning, tool call fragments, the finish reason, the final usage) to the
-- callback as it arrives; the call returns the assembled 'Reply'. The time to
-- the first token is the time to the first call of the callback.
--
-- The callback answers 'StopReading' to stop: the response is closed and the
-- call returns what was assembled, with 'streamedStopped' true. An exception
-- of the callback goes on, after the response is closed. A body is read
-- while it comes: no read waits more than 'endpointTimeoutSeconds'. To stop a
-- stream that sends nothing at all sooner, wrap the call in
-- 'System.Timeout.timeout', which closes the response too.
--
-- Failures, all 'CallFailure': a status that is not a success is 'CallRefused'
-- (or 'CallPromptTooLarge'), as for the other calls, before any delta; an
-- error object in the stream, an event that is not JSON and a body that ends
-- with no @[DONE]@ and no finish reason are 'CallBadAnswer'; a connection
-- that fails or stalls is 'CallEndpoint'. A server that ignores streaming and
-- answers a plain JSON completion is read as 'chatCompletion' reads it, and
-- the callback sees no delta. Failure texts hold no key and no address.
--
-- @
-- streamChatCompletion defaultRequestOptions client request $ \\delta -> do
--   case delta of
--     ContentDelta text -> putStr (T.unpack text)
--     _ -> pure ()
--   pure KeepReading
-- @
streamChatCompletion ::
  Chat.RequestOptions ->
  Client ->
  ModelRequest ->
  (Delta -> IO StreamControl) ->
  IO (Either CallFailure Streamed)
streamChatCompletion options client request onDelta =
  withCallResponse client chatCompletionsUrl "POST" (JsonBody (Chat.streamingRequestBody options request)) $ \case
    Left failure -> pure (Left failure)
    Right (_, readBody) -> readStream readBody
  where
    endpoint = clientEndpoint client
    secrets = endpointSecrets endpoint
    seconds = max 1 (endpointTimeoutSeconds endpoint)
    down = Left . CallEndpoint . EndpointDown
    cutOff = down "the endpoint closed the connection in the middle of its answer"
    shown message = scrubAddresses (redact secrets message)
    readOnce readBody = do
      next <- try (timeout (seconds * 1000000) readBody)
      pure $ case next of
        Left (_ :: HttpException) -> Left cutOff
        Right Nothing -> Left (down ("the endpoint sent nothing for " <> T.pack (show seconds) <> " seconds"))
        Right (Just bytes) -> Right bytes
    readStream readBody = loop emptySse emptyAssembly BS.empty True
      where
        -- The raw bytes are kept until the first event, for an endpoint that answers plain JSON.
        loop sse assembly raw sawNothing = do
          got <- readOnce readBody
          case got of
            Left failure -> pure failure
            Right bytes
              | BS.null bytes -> endOfBody sse assembly raw sawNothing
              | otherwise -> do
                  let (events, sse') = feedSse bytes sse
                      raw' = if sawNothing then raw <> bytes else BS.empty
                  consume sse' assembly raw' (sawNothing && null events) (map readFrame events)
        consume sse assembly raw sawNothing = \case
          [] -> loop sse assembly raw sawNothing
          frame : more -> do
            step <- applyFrameWith assembly frame
            case step of
              Left stopped -> pure (Right stopped)
              Right assembly'
                | frameEnds frame -> pure (finalResult assembly')
                | otherwise -> consume sse assembly' raw sawNothing more
        endOfBody sse assembly raw sawNothing = do
          let frames = map readFrame (finishSse sse)
          step <- foldFrames assembly frames
          case step of
            Left stopped -> pure (Right stopped)
            Right assembly'
              | sawNothing && null frames -> pure (plainJson raw)
              | otherwise -> pure (finalResult assembly')
        foldFrames assembly [] = pure (Right assembly)
        foldFrames assembly (frame : more) = do
          step <- applyFrameWith assembly frame
          case step of
            Left stopped -> pure (Left stopped)
            Right assembly' -> foldFrames assembly' more
        frameEnds = \case
          FrameDone -> True
          FrameError _ -> True
          FrameInvalid -> True
          _ -> False
    -- Deltas of a frame one by one, each given to the callback before it is added.
    applyFrameWith assembly frame = case frame of
      FrameDeltas deltas -> goDeltas assembly deltas
      other -> pure (Right (applyFrame other assembly))
    goDeltas assembly [] = pure (Right assembly)
    goDeltas assembly (delta : more) = do
      control <- onDelta delta
      let assembly' = applyDelta delta assembly
      case control of
        StopReading -> pure (Left (Streamed (assemblyReply assembly') True))
        KeepReading -> goDeltas assembly' more
    finalResult assembly = case finishAssembly assembly of
      Right reply -> Right (Streamed reply False)
      Left (StreamErrorFrame message) ->
        Left (CallBadAnswer ("the endpoint reported an error while streaming" <> suffix (shown message)))
      Left StreamInvalidFrame -> Left (CallBadAnswer "the stream holds an event that is not JSON")
      Left StreamCutOff -> cutOff
    suffix message = if T.null message then "" else ": " <> message
    plainJson raw = case eitherDecode (LBS.fromStrict raw) of
      Left _ -> Left (CallBadAnswer "the response is neither a stream nor valid JSON")
      Right value -> case parseReply value of
        Right reply -> Right (Streamed reply False)
        Left reason -> Left (CallBadAnswer (shown (reason <> suffix (errorMessage value))))

-- | Send an embedding request and read its vectors and usage from the answer.
createEmbeddings :: Client -> EmbeddingRequest -> IO (Either Text EmbeddingReply)
createEmbeddings client request = do
  result <- postEmbeddings client (embeddingRequestBody request)
  pure $ case result of
    Left failure -> Left (failureText failure)
    Right answer -> readEmbeddingAnswer (length (embeddingInput request)) answer

-- | Ask a llama.cpp server several typed questions about a state in one call. A failure is a
-- 'CallFailure': an input too large for the batch is 'CallPromptTooLarge', and a success that is
-- not a readable reply is 'CallBadAnswer'.
decide :: Client -> DecisionRequest -> IO (Either CallFailure DecisionReply)
decide client request = do
  result <- callText client systemoneUrl "POST" (JsonBody (decisionRequestBody request))
  pure $ do
    answer <- result
    value <- either (\reason -> Left (CallBadAnswer ("the response is not valid JSON: " <> T.pack reason))) Right (eitherDecode (answerBody answer))
    either (Left . CallBadAnswer) Right (parseDecisionReply request value)

-- | Ask a llama.cpp server to say a text and read all of the audio. The format of the samples is
-- read from the @Content-Type@ or from the WAV header, never assumed: a content type or a header
-- that cannot be read is 'CallBadAnswer'. The audio bytes are returned unchanged.
synthesizeSpeech :: Client -> SpeechRequest -> IO (Either CallFailure SpeechAudio)
synthesizeSpeech client request = do
  result <- callBinary client ttsUrl "POST" (JsonBody (speechRequestBody request))
  pure $ do
    answer <- result
    (format, samples) <-
      either (Left . CallBadAnswer) Right (speechFormatOf (lookup "content-type" (answerHeaders answer)) (LBS.toStrict (answerBody answer)))
    pure (SpeechAudio format samples)

-- | Ask a llama.cpp server for its properties (@GET \/props@, at the root of the server), among
-- them the voices its speech model offers. Give the model name when the server is a router:
-- it is sent as @?model=NAME@, percent-encoded. Only llama.cpp serves this route; the call does
-- not run a model and does not load one. A failure is a 'CallFailure'; an answer that is not a JSON
-- object is 'CallBadAnswer'.
--
-- > props <- fetchServerProps client (Just "tts-model")
-- > either (const []) serverVoices props
fetchServerProps :: Client -> Maybe Text -> IO (Either CallFailure ServerProps)
fetchServerProps client model = do
  result <- callText client (\address -> rootUrl address <> "/props" <> query) "GET" NoBody
  pure $ do
    answer <- result
    value <- either (\reason -> Left (CallBadAnswer ("the response is not valid JSON: " <> T.pack reason))) Right (eitherDecode (answerBody answer))
    either (Left . CallBadAnswer) Right (parseServerProps value)
  where
    query = maybe "" (\name -> "?model=" <> decodeUtf8 (urlEncode True (encodeUtf8 name))) model

-- | Send audio as a @multipart\/form-data@ body and read the text heard. A failure is a
-- 'CallFailure'; a success that cannot be read is 'CallBadAnswer'.
transcribe :: Client -> TranscriptionRequest -> IO (Either CallFailure TranscriptionReply)
transcribe client request = do
  result <- callText client transcriptionsUrl "POST" (FormBody (transcriptionParts request))
  pure $ do
    answer <- result
    either (Left . CallBadAnswer) Right (parseTranscriptionReply (transcribeResponseFormat request) (answerBody answer))

-- | A speech answer being read: its format, known before the first read, and the rest of the body.
-- It is valid only inside 'withSpeechStream'.
data SpeechStream = SpeechStream
  { streamFormat :: SampleFormat
  , streamRead :: IO ByteString
  , streamPending :: IORef ByteString
  }

-- | Ask for speech and read the answer as it arrives. The action gets the stream, or the failure;
-- the format is read from the @Content-Type@ or the WAV header before it gets the stream. The
-- response is closed when the action ends, whether it returns or throws.
withSpeechStream ::
  Client -> SpeechRequest -> (Either CallFailure SpeechStream -> IO a) -> IO a
withSpeechStream client request act =
  withCallResponse client ttsUrl "POST" (JsonBody (speechRequestBody request)) $ \case
    Left failure -> act (Left failure)
    Right (headers, readBody) -> do
      opened <- openStream (lookup "content-type" headers) readBody
      case opened of
        Left reason -> act (Left (CallBadAnswer reason))
        Right (format, first) -> do
          pending <- newIORef first
          act (Right (SpeechStream format readBody pending))

-- | Read the format, and the bytes after a WAV header, from the start of the body.
openStream :: Maybe Text -> IO ByteString -> IO (Either Text (SampleFormat, ByteString))
openStream contentType readBody = case contentType of
  Just value
    | isWav value -> gather BS.empty
    | Just format <- sampleFormatFromContentType value -> pure (Right (format, BS.empty))
  _ -> pure (Left "the speech answer has a content type that is not audio/wav or readable audio/pcm")
  where
    isWav value = any (`T.isPrefixOf` T.toLower (T.strip value)) ["audio/wav", "audio/x-wav", "audio/wave"]
    gather buffer = do
      more <- readBody
      let buffered = buffer <> more
      case stripWavHeader buffered of
        Right found -> pure (Right found)
        Left reason
          | BS.null more || BS.length buffered > 65536 -> pure (Left reason)
          | otherwise -> gather buffered

-- | The format of the samples of a stream.
speechStreamFormat :: SpeechStream -> SampleFormat
speechStreamFormat = streamFormat

-- | The next chunk of samples, as soon as the server has sent one. A chunk always holds whole
-- samples: the bytes of a sample split by the network are held until the rest arrives. An empty
-- chunk is the end. A connection that fails in the middle of the answer throws an
-- 'HttpException'; 'streamSpeech' turns it into a failure.
readSpeechChunk :: SpeechStream -> IO ByteString
readSpeechChunk stream = do
  pending <- readIORef (streamPending stream)
  let width = case sampleEncoding (streamFormat stream) of
        PcmS16LE -> 2
        PcmF32LE -> 4
      (ready, rest) = BS.splitAt (BS.length pending - BS.length pending `mod` width) pending
  if not (BS.null ready)
    then writeIORef (streamPending stream) rest >> pure ready
    else do
      more <- streamRead stream
      if BS.null more
        then pure BS.empty
        else writeIORef (streamPending stream) (pending <> more) >> readSpeechChunk stream

-- | Ask for speech and call the action with the format and each chunk of samples, as they arrive.
-- A connection that fails in the middle of the answer is an 'EndpointFailure' result.
streamSpeech ::
  Client -> SpeechRequest -> (SampleFormat -> ByteString -> IO ()) -> IO (Either CallFailure ())
streamSpeech client request onChunk = withSpeechStream client request $ \case
  Left failure -> pure (Left failure)
  Right stream -> loop stream
  where
    loop stream = do
      next <- try (readSpeechChunk stream)
      case next of
        Left (_ :: HttpException) ->
          pure (Left (CallEndpoint (EndpointDown "the endpoint closed the connection in the middle of its answer")))
        Right chunk
          | BS.null chunk -> pure (Right ())
          | otherwise -> onChunk (speechStreamFormat stream) chunk >> loop stream

-- | The format and the samples of audio bytes, from the content type of the answer.
speechFormatOf :: Maybe Text -> ByteString -> Either Text (SampleFormat, ByteString)
speechFormatOf contentType bytes = case contentType of
  Just value
    | any (`T.isPrefixOf` T.toLower (T.strip value)) ["audio/wav", "audio/x-wav", "audio/wave"] ->
        stripWavHeader bytes
    | Just format <- sampleFormatFromContentType value -> Right (format, bytes)
  _ -> Left "the speech answer has a content type that is not audio/wav or readable audio/pcm"

readChatAnswer :: HttpAnswer -> Either Text Reply
readChatAnswer answer
  | isSuccess (answerStatus answer) =
      case eitherDecode (answerBody answer) of
        Left reason -> Left ("the response is not valid JSON: " <> T.pack reason)
        Right value -> parseReply value
  | otherwise = Left (statusMessage answer)

readEmbeddingAnswer :: Int -> HttpAnswer -> Either Text EmbeddingReply
readEmbeddingAnswer count answer
  | isSuccess (answerStatus answer) =
      case eitherDecode (answerBody answer) of
        Left reason -> Left ("the response is not valid JSON: " <> T.pack reason)
        Right value -> parseEmbeddingReply count value
  | otherwise = Left (statusMessage answer)

statusMessage :: HttpAnswer -> Text
statusMessage answer =
  case eitherDecode (answerBody answer) of
    Right value ->
      let message = scrubAddresses (errorMessage value)
       in prefix <> if T.null message then "" else ": " <> message
    Left _ -> prefix
  where
    prefix = "the endpoint answered with status " <> T.pack (show (answerStatus answer))

failureText :: EndpointFailure -> Text
failureText = \case
  EndpointNotConfigured reason -> reason
  EndpointDown reason -> reason

isSuccess :: Int -> Bool
isSuccess status = status >= 200 && status < 300

