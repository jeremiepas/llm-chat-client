-- | Requests and audio of the llama.cpp speech endpoint @POST \/tts@, and the pure helpers on
-- samples.
--
-- The facts here are read from the llama.cpp server of build b12129. @\/tts@ is llama.cpp's own
-- route: a LiteLLM proxy does not pass it, so a speech call needs the address of the llama.cpp
-- server (or router) itself.
--
-- This module has no IO. The calls are 'LLM.Chat.Client.synthesizeSpeech',
-- 'LLM.Chat.Client.withSpeechStream' and 'LLM.Chat.Client.streamSpeech'; the voices a model offers
-- are asked with 'LLM.Chat.Client.fetchServerProps'.
module LLM.Chat.Speech
  ( -- * Requests
    SpeechRequest (..)
  , defaultSpeechRequest
  , speechRequestBody
    -- * Sample formats
  , SampleEncoding (..)
  , SampleFormat (..)
  , sampleFormatFromContentType
  , stripWavHeader
  , float32ToPcm16
    -- * Audio
  , SpeechAudio (..)
    -- * Server properties
  , ServerProps (..)
  , parseServerProps
  ) where

import Data.Aeson (Object, Value (..))
import Data.Aeson.KeyMap qualified as KM
import Data.Vector qualified as V

import Data.Aeson.Encoding (Encoding, encodingToLazyByteString)
import Data.Aeson.Encoding qualified as E
import Data.ByteString.Lazy qualified as LBS
import Data.Bits (shiftL, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder (int16LE, toLazyByteString)
import Data.Int (Int16)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Float (castWord32ToFloat)
import Text.Read (readMaybe)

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

-- | How the samples of an audio answer are written. Both are little-endian.
data SampleEncoding
  = -- | Signed 16-bit integers.
    PcmS16LE
  | -- | 32-bit floats.
    PcmF32LE
  deriving stock (Eq, Show)

-- | The format of the samples of an audio answer.
data SampleFormat = SampleFormat
  { sampleEncoding :: SampleEncoding
  -- ^ How a sample is written.
  , sampleRate :: Int
  -- ^ Samples per second.
  , sampleChannels :: Int
  -- ^ The number of channels.
  }
  deriving stock (Eq, Show)

-- | Read the format of raw samples from a @Content-Type@ such as
-- @audio\/pcm;rate=24000;encoding=float;bits=32@. The rate is required; the encoding is float
-- with 32 bits and signed integer with 16 bits (the default); the channels default to one. Any
-- other content type, or a parameter that cannot be read, gives 'Nothing'.
sampleFormatFromContentType :: Text -> Maybe SampleFormat
sampleFormatFromContentType contentType = case map T.strip (T.splitOn ";" (T.toLower contentType)) of
  "audio/pcm" : params -> do
    let parameters = [(T.strip k, T.strip (T.drop 1 v)) | param <- params, let (k, v) = T.breakOn "=" param]
    rate <- lookup "rate" parameters >>= number
    channels <- maybe (Just 1) number (lookup "channels" parameters)
    encoding <- case (lookup "encoding" parameters, lookup "bits" parameters) of
      (Just "float", Just "32") -> Just PcmF32LE
      (Just "float", Nothing) -> Just PcmF32LE
      (Just "float", _) -> Nothing
      (_, bits) | bits `elem` [Nothing, Just "16"] -> Just PcmS16LE
      _ -> Nothing
    if rate > 0 && channels > 0 then Just (SampleFormat encoding rate channels) else Nothing
  _ -> Nothing
  where
    number = readMaybe . T.unpack

-- | Read the format and the samples of a WAV file: the @fmt @ chunk is read, every other chunk
-- before @data@ is skipped, and the samples are the bytes of @data@ (all the remaining bytes when
-- the data size is @0xFFFFFFFF@, as in a streamed header, or larger than what is there). Only PCM
-- with 16 bits and float with 32 bits are read; anything else gives a 'Left'.
stripWavHeader :: ByteString -> Either Text (SampleFormat, ByteString)
stripWavHeader bytes
  | BS.take 4 bytes /= "RIFF" = Left "the audio is not a RIFF file"
  | BS.take 4 (BS.drop 8 bytes) /= "WAVE" = Left "the audio is not a WAVE file"
  | otherwise = chunks Nothing (BS.drop 12 bytes)
  where
    chunks format rest
      | BS.length rest < 8 = Left "the WAV file has no data chunk"
      | otherwise =
          let name = BS.take 4 rest
              size = le32 (BS.drop 4 rest)
              body = BS.drop 8 rest
              available = BS.length body
              len = if size > available then available else size
              next = BS.drop (len + len `mod` 2) body
           in case name of
                "fmt " -> readFormat (BS.take len body) >>= \found -> chunks (Just found) next
                "data" -> case format of
                  Just found -> Right (found, BS.take len body)
                  Nothing -> Left "the WAV file has no fmt chunk before its data"
                _ -> chunks format next
    readFormat body
      | BS.length body < 16 = Left "the fmt chunk of the WAV file is too short"
      | otherwise =
          let tag = le16 body
              channels = le16 (BS.drop 2 body)
              rate = le32 (BS.drop 4 body)
              bits = le16 (BS.drop 14 body)
           in case (tag, bits) of
                (1, 16) -> Right (SampleFormat PcmS16LE rate channels)
                (3, 32) -> Right (SampleFormat PcmF32LE rate channels)
                _ -> Left "the WAV file is neither PCM with 16 bits nor float with 32 bits"

le16 :: ByteString -> Int
le16 b = fromIntegral (BS.index b 0) .|. (fromIntegral (BS.index b 1) `shiftL` 8)

le32 :: ByteString -> Int
le32 b = le16 b .|. (le16 (BS.drop 2 b) `shiftL` 16)

-- | Turn float32 little-endian samples into PCM16 little-endian samples: each value is clamped to
-- [-1, 1], multiplied by 32767 and rounded to the nearest integer; a not-a-number value gives 0.
-- Trailing bytes that do not make a whole sample are dropped.
float32ToPcm16 :: ByteString -> ByteString
float32ToPcm16 bytes =
  BS.toStrict (toLazyByteString (foldMap (int16LE . toPcm . sampleAt) [0 .. BS.length bytes `div` 4 - 1]))
  where
    sampleAt i =
      castWord32ToFloat . fromIntegral $ le32 (BS.drop (4 * i) bytes)
    toPcm :: Float -> Int16
    toPcm x
      | isNaN x = 0
      | otherwise = round (max (-1) (min 1 x) * 32767)

-- | The audio of a speech answer: its format, read from the answer, and its samples, unchanged.
data SpeechAudio = SpeechAudio
  { speechAudioFormat :: SampleFormat
  -- ^ The format of the samples.
  , speechAudioSamples :: ByteString
  -- ^ The samples, without any WAV header.
  }
  deriving stock (Eq, Show)

-- | The properties of a llama.cpp server, read from @GET \/props@.
data ServerProps = ServerProps
  { serverVoices :: [Text]
  -- ^ The voices of the speech model: empty when the model has none predefined, when the list is
  -- missing (a text model) or when it holds no string.
  , serverPropsObject :: Object
  -- ^ The whole answer, for the properties this library does not read.
  }
  deriving stock (Eq, Show)

-- | Read the answer of @GET \/props@. A missing, empty or malformed @voices@ gives no voice and an
-- unknown field is kept in 'serverPropsObject'; only an answer that is not a JSON object is a
-- 'Left'.
parseServerProps :: Value -> Either Text ServerProps
parseServerProps = \case
  Object top -> Right (ServerProps (voices (KM.lookup "voices" top)) top)
  _ -> Left "the props answer is not a JSON object"
  where
    voices = \case
      Just (Array items) -> [name | String name <- V.toList items]
      _ -> []
