module LLM.Chat.RejectionSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import LLM.Chat
import Test.Hspec

spec :: Spec
spec = do
  describe "classifyRejection batch size" $
    it "The llama.cpp batch message is a size rejection" $ do
      classifyRejection 500 "input (274 tokens) is too large to process. increase the physical batch size (current batch size: 256)"
        `shouldBe` RejectedForSize
      classifyRejection 400 "the question and its options (300 tokens) are too large to process. increase the batch size (current batch size: 256)"
        `shouldBe` RejectedForSize

  describe "classifyRejection" $
    it "tells a context-size error, a server that is down, a refused key and any other rejection apart" $ do
      classifyRejection 400 "the request exceeds the available context size · exceed_context_size_error"
        `shouldBe` RejectedForSize
      classifyRejection 400 "This model's maximum context length is 8192 tokens · context_length_exceeded"
        `shouldBe` RejectedForSize
      classifyRejection 500 "litellm.InternalServerError: Connection error."
        `shouldBe` RejectedUnreachable
      classifyRejection 503 "" `shouldBe` RejectedUnreachable
      classifyRejection 504 "Gateway Time-out" `shouldBe` RejectedUnreachable
      classifyRejection 401 "invalid key sk-1234" `shouldBe` RejectedCredentials
      classifyRejection 403 "forbidden" `shouldBe` RejectedCredentials
      classifyRejection 500 "grammar too large" `shouldBe` RejectedOther
      classifyRejection 400 "tools and response_format cannot be combined" `shouldBe` RejectedOther

  describe "errorMessage" $
    it "reads the message of an error body, with its type and code when it gives them" $ do
      errorMessage
        ( object
            [ "error"
                .= object
                  [ "message" .= ("no slot" :: String)
                  , "type" .= ("unavailable" :: String)
                  , "code" .= (503 :: Int)
                  ]
            ]
        )
        `shouldBe` "no slot · unavailable · 503"
      errorMessage (object ["error" .= ("plain" :: String)]) `shouldBe` "plain"
      errorMessage (object ["detail" .= ("not found" :: String)]) `shouldBe` "not found"
      errorMessage (String "top level") `shouldBe` "top level"
      errorMessage (object []) `shouldBe` ""

  describe "scrubAddresses" $
    it "removes every address and leaves ordinary text alone" $ do
      scrubAddresses "failed at http://192.0.2.7:8080/v1/chat (see https://gw.example.org/docs), retry"
        `shouldBe` "failed at <address> (see <address>), retry"
      scrubAddresses "nothing to hide: a/b" `shouldBe` "nothing to hide: a/b"
