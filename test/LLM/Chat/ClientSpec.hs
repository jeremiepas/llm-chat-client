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
