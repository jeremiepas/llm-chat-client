module LLM.Chat.RealtimeSpec (spec) where

import LLM.Chat.Realtime (realtimeUrl)
import Test.Hspec

spec :: Spec
spec = describe "LLM.Chat.Realtime" $ do
  describe "realtimeUrl" $ do
    it "An https base URL becomes a wss URL" $
      realtimeUrl "https://gw.example.org" "gpt-realtime"
        `shouldBe` Right "wss://gw.example.org/v1/realtime?model=gpt-realtime"
    it "A base URL that already ends in /v1 does not get it twice" $
      realtimeUrl "http://127.0.0.1:4000/v1/" "gpt-realtime"
        `shouldBe` Right "ws://127.0.0.1:4000/v1/realtime?model=gpt-realtime"
    it "percent-encodes a model name with a space" $
      realtimeUrl "https://gw.example.org" "my model"
        `shouldBe` Right "wss://gw.example.org/v1/realtime?model=my%20model"
    it "keeps a ws base URL as it is" $
      realtimeUrl "ws://localhost:9000" "m"
        `shouldBe` Right "ws://localhost:9000/v1/realtime?model=m"
    it "refuses another scheme" $
      realtimeUrl "ftp://gw.example.org" "m" `shouldSatisfy` isLeft
    it "refuses a text that is not a URL" $
      realtimeUrl "gw.example.org" "m" `shouldSatisfy` isLeft
  where
    isLeft = either (const True) (const False)
