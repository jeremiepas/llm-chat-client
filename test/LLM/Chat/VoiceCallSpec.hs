module LLM.Chat.VoiceCallSpec (spec) where

import Control.Concurrent.MVar (newEmptyMVar, putMVar)
import LLM.Chat.Client
import LLM.Chat.FakeHttp
import Test.Hspec

spec :: Spec
spec = describe "FakeHttp" $ do
  it "hands the request to the test and answers with the canned body" $
    withFakeHttp (jsonReply "{\"ok\":true}") $ \endpoint received -> do
      client <- newClient endpoint
      answer <- postChat client "{\"a\":1}"
      request <- received
      receivedMethod request `shouldBe` "POST"
      receivedPath request `shouldBe` "/v1/chat/completions"
      receivedBody request `shouldBe` "{\"a\":1}"
      lookup "content-type" (receivedHeaders request) `shouldBe` Just "application/json"
      fmap answerBody answer `shouldBe` Right "{\"ok\":true}"

  it "answers chunked, waiting on a variable between chunks" $ do
    gate <- newEmptyMVar
    let reply = Reply 200 [] (Chunked [Chunk "ab", WaitFor gate, Chunk "cd"])
    withFakeHttp reply $ \endpoint _ -> do
      client <- newClient endpoint
      putMVar gate ()
      answer <- postChat client "{}"
      fmap answerBody answer `shouldBe` Right "abcd"
