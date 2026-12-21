module LLM.Chat.SpeechSpec (spec) where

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
