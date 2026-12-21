-- | Requests and replies of the transcription endpoint @POST \/v1\/audio\/transcriptions@, served
-- by llama.cpp and passed by a LiteLLM proxy when @response_format@ is @json@.
--
-- The facts here are read from the llama.cpp server of build b12129, which accepts only
-- @response_format=json@ (the default here). A LiteLLM proxy passes a transcription made with
-- @response_format=json@.
--
-- This module has no IO. The call is 'LLM.Chat.Client.transcribe'.
module LLM.Chat.Transcription
  ( TranscriptionRequest (..)
  , defaultTranscriptionRequest
  , transcriptionParts
  , TranscriptionReply (..)
  , parseTranscriptionReply
  ) where

import Data.Aeson (Value (..), eitherDecode)
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8With, encodeUtf8)
import Data.Text.Encoding.Error (lenientDecode)
import LLM.Chat.Tokens (Usage (..))
import Network.HTTP.Client.MultipartFormData (Part, PartM (..), partBS, partFileRequestBody)
import Network.HTTP.Client (RequestBody (..))

-- | A transcription request.
data TranscriptionRequest = TranscriptionRequest
  { transcribeModel :: Text
  -- ^ The model name.
  , transcribeAudio :: ByteString
  -- ^ The audio file.
  , transcribeFileName :: Text
  -- ^ The file name sent with the audio.
  , transcribeMediaType :: Text
  -- ^ The media type sent with the audio.
  , transcribeLanguage :: Maybe Text
  -- ^ The language of the audio, when known.
  , transcribePrompt :: Maybe Text
  -- ^ A prompt that guides the transcription.
  , transcribeResponseFormat :: Maybe Text
  -- ^ The @response_format@; 'Nothing' leaves it out.
  }
  deriving stock (Eq, Show)

-- | A request for a model and a WAV file: named @a.wav@, of type @audio\\/wav@, with the response
-- format @json@, the only one llama.cpp accepts.
defaultTranscriptionRequest :: Text -> ByteString -> TranscriptionRequest
defaultTranscriptionRequest model audio =
  TranscriptionRequest model audio "a.wav" "audio/wav" Nothing Nothing (Just "json")

-- | The fields of the @multipart\\/form-data@ body, in this order: @model@, @language@, @prompt@
-- and @response_format@ when set, then @file@.
transcriptionParts :: TranscriptionRequest -> [Part]
transcriptionParts request =
  [partBS "model" (encodeUtf8 (transcribeModel request))]
    <> [partBS name (encodeUtf8 value) | (name, Just value) <- optional]
    <> [ (partFileRequestBody "file" (T.unpack (transcribeFileName request)) (RequestBodyBS (transcribeAudio request)))
          { partContentType = Just (encodeUtf8 (transcribeMediaType request))
          }
       ]
  where
    optional =
      [ ("language", transcribeLanguage request)
      , ("prompt", transcribePrompt request)
      , ("response_format", transcribeResponseFormat request)
      ]

-- | A transcription reply.
data TranscriptionReply = TranscriptionReply
  { transcribedText :: Text
  -- ^ The text heard.
  , transcribedLanguage :: Maybe Text
  -- ^ The language, when the server reports one.
  , transcribedUsage :: Maybe Usage
  -- ^ The token usage, when the server reports it.
  }
  deriving stock (Eq, Show)

-- | Read a reply body, given the response format that was asked for. For @text@ the whole body is
-- the text; for anything else the body is JSON with a @text@ field.
parseTranscriptionReply :: Maybe Text -> LBS.ByteString -> Either Text TranscriptionReply
parseTranscriptionReply format body
  | format == Just "text" = Right (TranscriptionReply (decodeUtf8With lenientDecode (LBS.toStrict body)) Nothing Nothing)
  | otherwise = case eitherDecode body of
      Left reason -> Left ("the response is not valid JSON: " <> T.pack reason)
      Right (Object top) -> case KM.lookup "text" top of
        Just (String text) ->
          Right
            TranscriptionReply
              { transcribedText = text
              , transcribedLanguage = case KM.lookup "language" top of
                  Just (String language) -> Just language
                  _ -> Nothing
              , transcribedUsage = case KM.lookup "usage" top of
                  Just (Object usage) ->
                    Just
                      Usage
                        { usagePromptTokens = int usage "input_tokens"
                        , usageCompletionTokens = int usage "output_tokens"
                        , usageTotalTokens = int usage "total_tokens"
                        }
                  _ -> Nothing
              }
        _ -> Left "the transcription reply has no text"
      Right _ -> Left "the transcription reply is not a JSON object"
  where
    int object' key = case KM.lookup key object' of
      Just (Number n) -> toBoundedInteger n
      _ -> Nothing
