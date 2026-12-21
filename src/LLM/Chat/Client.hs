-- | The HTTP transport for "LLM.Chat" and "LLM.Chat.Embedding".
--
-- A 'Client' owns one connection manager and one 'Endpoint'. Requests are
-- sent only to that endpoint. Response headers and bodies are searched for
-- the API key and for the parts of the endpoint address and those values are
-- replaced before they are returned. A connection failure is described by
-- its kind, never by the text of the exception, which can name the host.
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
  , createEmbeddings
    -- * Voice calls
  , decide
  , synthesizeSpeech
    -- * Redaction
  , redact
  , endpointSecrets
  ) where

import Data.Aeson (eitherDecode)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import LLM.Chat (ModelRequest, Reply, errorMessage, parseReply, scrubAddresses)
import LLM.Chat qualified as Chat
import LLM.Chat.Decision (DecisionReply, DecisionRequest, decisionRequestBody, parseDecisionReply)
import LLM.Chat.Speech
  ( SampleFormat
  , SpeechAudio (..)
  , SpeechRequest
  , sampleFormatFromContentType
  , speechRequestBody
  , stripWavHeader
  )
import LLM.Chat.Embedding
  ( EmbeddingReply
  , EmbeddingRequest (..)
  , embeddingRequestBody
  , parseEmbeddingReply
  )
import LLM.Chat.Client.Internal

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
chatCompletion client request = do
  result <- postChat client (Chat.requestBody request)
  pure $ case result of
    Left failure -> Left (failureText failure)
    Right answer -> readChatAnswer answer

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

