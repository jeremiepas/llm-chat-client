module LLM.Chat.TranscriptionSpec (spec) where

import LLM.Chat.Tokens (Usage (..))
import LLM.Chat.Transcription
import Test.Hspec

spec :: Spec
spec = describe "parseTranscriptionReply" $ do
  it "The llama.cpp reply is read" $
    parseTranscriptionReply (Just "json")
      "{\"type\":\"transcript.text.done\",\"text\":\"Hello this is a test.\",\"usage\":{\"type\":\"tokens\",\"input_tokens\":44,\"output_tokens\":7,\"total_tokens\":51}}"
      `shouldBe` Right (TranscriptionReply "Hello this is a test." Nothing (Just (Usage (Just 44) (Just 7) (Just 51))))
  it "A reported language is kept" $
    parseTranscriptionReply Nothing "{\"text\":\"Bonjour\",\"language\":\"french\",\"duration\":1.2}"
      `shouldBe` Right (TranscriptionReply "Bonjour" (Just "french") Nothing)
  it "takes the whole body for the text format" $
    parseTranscriptionReply (Just "text") "plain words\n"
      `shouldBe` Right (TranscriptionReply "plain words\n" Nothing Nothing)
