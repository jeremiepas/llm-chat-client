module LLM.Chat.ClientSpec (spec) where

import Data.Text (Text)
import LLM.Chat.Client
import Test.Hspec

spec :: Spec
spec = do
  describe "chatCompletionsUrl" $
    it "asks under /v1 of the address, and does not add /v1 twice" $ do
      chatCompletionsUrl "https://gw.example.org" `shouldBe` "https://gw.example.org/v1/chat/completions"
      chatCompletionsUrl "https://gw.example.org/" `shouldBe` "https://gw.example.org/v1/chat/completions"
      chatCompletionsUrl "https://gw.example.org/v1/" `shouldBe` "https://gw.example.org/v1/chat/completions"

  describe "embeddingsUrl" $
    it "asks under /v1 of the address, and does not add /v1 twice" $ do
      embeddingsUrl "https://gw.example.org" `shouldBe` "https://gw.example.org/v1/embeddings"
      embeddingsUrl "https://gw.example.org/v1/" `shouldBe` "https://gw.example.org/v1/embeddings"

  describe "voice addresses" $ do
    it "The decision address is under /v1" $ do
      systemoneUrl "https://gw.example.org" `shouldBe` "https://gw.example.org/v1/systemone"
      systemoneUrl "https://gw.example.org/v1/" `shouldBe` "https://gw.example.org/v1/systemone"
    it "The speech and router addresses drop a trailing /v1" $ do
      ttsUrl "http://127.0.0.1:8080/v1/" `shouldBe` "http://127.0.0.1:8080/tts"
      routerUrl "load" "http://127.0.0.1:8080/v1/" `shouldBe` "http://127.0.0.1:8080/models/load"
      routerUrl "" "http://127.0.0.1:8080" `shouldBe` "http://127.0.0.1:8080/models"
      rootUrl "http://h:1/" `shouldBe` "http://h:1"
    it "The transcription address is under /v1" $
      transcriptionsUrl "http://127.0.0.1:8080" `shouldBe` "http://127.0.0.1:8080/v1/audio/transcriptions"

  describe "callPromptTooLarge" $ do
    it "reads both llama.cpp messages" $ do
      callPromptTooLarge "input (274 tokens) is too large to process. increase the physical batch size (current batch size: 256)"
        `shouldBe` Just (Just 274, Just 256)
      callPromptTooLarge "the question and its options (300 tokens) are too large to process. increase the batch size (current batch size: 256)"
        `shouldBe` Just (Just 300, Just 256)
    it "accepts a message without numbers" $
      callPromptTooLarge "the input is too large to process" `shouldBe` Just (Nothing, Nothing)
    it "ignores an unrelated message" $
      callPromptTooLarge "model not found" `shouldBe` Nothing

  describe "redact" $
    it "replaces every occurrence of every value" $
      redact ["sk-abc", "gw.example.org"] "key sk-abc at https://gw.example.org/v1, again sk-abc"
        `shouldBe` "key <redacted> at https://<redacted>/v1, again <redacted>"

  describe "defaultEndpoint" $
    it "uses the address and leaves authentication off" $
      defaultEndpoint ("https://gw.example.org" :: Text)
        `shouldBe` MkEndpoint "https://gw.example.org" Nothing [] 600

  describe "postChat" $
    it "refuses an address that is not a URL without sending a request" $ do
      client <- newClient (defaultEndpoint "not a URL")
      result <- postChat client "{}"
      result `shouldBe` Left (EndpointNotConfigured "the endpoint address is not a URL")
