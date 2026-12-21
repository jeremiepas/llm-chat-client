-- | Requests and audio of the llama.cpp speech endpoint @POST \/tts@, and the pure helpers on
-- samples.
--
-- This module has no IO. The calls are 'LLM.Chat.Client.synthesizeSpeech',
-- 'LLM.Chat.Client.withSpeechStream' and 'LLM.Chat.Client.streamSpeech'.
module LLM.Chat.Speech
  ( -- * Requests
    SpeechRequest (..)
  , defaultSpeechRequest
  , speechRequestBody
  ) where

import Data.Aeson.Encoding (Encoding, encodingToLazyByteString)
import Data.Aeson.Encoding qualified as E
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)

-- | A speech request. A field that is 'Nothing' is not written.
data SpeechRequest = SpeechRequest
  { speechModel :: Text
  -- ^ The model name.
  , speechInput :: Text
  -- ^ The text to say.
  , speechLang :: Maybe Text
  -- ^ The language, for example @fr@.
  , speechVoice :: Maybe Text
  -- ^ The voice.
  , speechNPredict :: Maybe Int
  -- ^ A limit on the number of audio frames.
  , speechResponseFormat :: Maybe Text
  -- ^ @wav@ or @pcm@.
  , speechStream :: Maybe Bool
  -- ^ Whether the server streams the answer as it makes it.
  }
  deriving stock (Eq, Show)

-- | A request for a model and a text, with every optional field unset.
defaultSpeechRequest :: Text -> Text -> SpeechRequest
defaultSpeechRequest model input = SpeechRequest model input Nothing Nothing Nothing Nothing Nothing

-- | The body of @POST \/tts@ for a request.
speechRequestBody :: SpeechRequest -> LBS.ByteString
speechRequestBody = encodingToLazyByteString . requestEncoding

requestEncoding :: SpeechRequest -> Encoding
requestEncoding request =
  E.pairs
    ( E.pair "model" (E.text (speechModel request))
        <> E.pair "input" (E.text (speechInput request))
        <> foldMap (E.pair "lang" . E.text) (speechLang request)
        <> foldMap (E.pair "voice" . E.text) (speechVoice request)
        <> foldMap (E.pair "n_predict" . E.int) (speechNPredict request)
        <> foldMap (E.pair "response_format" . E.text) (speechResponseFormat request)
        <> foldMap (E.pair "stream" . E.bool) (speechStream request)
    )
