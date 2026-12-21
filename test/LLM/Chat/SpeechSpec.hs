module LLM.Chat.SpeechSpec (spec) where

import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import LLM.Chat.Speech
import Test.Hspec

spec :: Spec
spec = do
  describe "speechRequestBody" $
    it "Unset fields are not written" $
      speechRequestBody
        (defaultSpeechRequest "audio" "Bonjour")
          { speechLang = Just "fr"
          , speechResponseFormat = Just "pcm"
          , speechStream = Just True
          }
        `shouldBe` "{\"model\":\"audio\",\"input\":\"Bonjour\",\"lang\":\"fr\",\"response_format\":\"pcm\",\"stream\":true}"

  describe "stripWavHeader" $ do
    it "A chunk before the data is skipped" $
      stripWavHeader
        (BC.pack "RIFF" <> word32 100 <> BC.pack "WAVE" <> fmtChunk 16000 <> BC.pack "LIST" <> word32 6 <> BS.replicate 6 0 <> BC.pack "data" <> word32 4 <> BS.pack [1, 2, 3, 4])
        `shouldBe` Right (SampleFormat PcmS16LE 16000 1, BS.pack [1, 2, 3, 4])
    it "reads a streamed header whose sizes are 0xFFFFFFFF" $
      stripWavHeader
        (BC.pack "RIFF" <> word32 0xFFFFFFFF <> BC.pack "WAVE" <> fmtChunk 24000 <> BC.pack "data" <> word32 0xFFFFFFFF <> BS.pack [1 .. 6])
        `shouldBe` Right (SampleFormat PcmS16LE 24000 1, BS.pack [1 .. 6])
    it "Not a WAV file" $
      stripWavHeader (BC.pack "OggS and the rest") `shouldSatisfy` either (const True) (const False)

  describe "sampleFormatFromContentType" $ do
    it "reads rate, encoding and bits" $
      sampleFormatFromContentType "audio/pcm;rate=16000;encoding=float;bits=32"
        `shouldBe` Just (SampleFormat PcmF32LE 16000 1)
    it "gives Nothing without a rate" $ do
      sampleFormatFromContentType "audio/pcm;encoding=float;bits=32" `shouldBe` Nothing
      sampleFormatFromContentType "audio/ogg" `shouldBe` Nothing

word32 :: Int -> BS.ByteString
word32 n = BS.pack [fromIntegral (n `div` (256 ^ i) `mod` 256) | i <- [0 .. 3 :: Int]]

word16 :: Int -> BS.ByteString
word16 n = BS.pack [fromIntegral (n `mod` 256), fromIntegral (n `div` 256 `mod` 256)]

-- A fmt chunk: PCM16, mono.
fmtChunk :: Int -> BS.ByteString
fmtChunk rate =
  BC.pack "fmt " <> word32 16 <> word16 1 <> word16 1 <> word32 rate <> word32 (rate * 2) <> word16 2 <> word16 16
