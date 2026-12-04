module LLM.Chat.ReplySpec (spec) where

import Data.Aeson (Value (..), decode, object, (.=))
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import LLM.Chat
import Test.Hspec

replyValue :: Value
replyValue =
  object
    [ "model" .= ("served-model" :: Text)
    , "choices"
        .= [ object
               [ "message"
                   .= object
                     [ "content" .= ("hello" :: Text)
                     , "reasoning_content" .= ("because" :: Text)
                     , "tool_calls"
                         .= [ object
                                [ "id" .= ("call_1" :: Text)
                                , "type" .= ("function" :: Text)
                                , "function"
                                    .= object
                                      [ "name" .= ("finish" :: Text)
                                      , "arguments" .= ("{\"ok\":true}" :: Text)
                                      ]
                                ]
                            ]
                     ]
               , "finish_reason" .= ("tool_calls" :: Text)
               ]
           ]
    , "usage"
        .= object
          [ "prompt_tokens" .= (10 :: Int)
          , "completion_tokens" .= (4 :: Int)
          , "total_tokens" .= (14 :: Int)
          ]
    ]

expectedReply :: Reply
expectedReply =
  Reply
    { replyModel = Just "served-model"
    , replyContent = "hello"
    , replyReasoning = Just "because"
    , replyCalls = [ToolCall "call_1" "finish" "{\"ok\":true}"]
    , replyFinishReason = Just "tool_calls"
    , replyUsage = Just (Usage (Just 10) (Just 4) (Just 14))
    }

spec :: Spec
spec = do
  describe "parseReply" $ do
    it "reads the model that answered, the text, the reasoning, the calls and the usage" $
      parseReply replyValue `shouldBe` Right expectedReply

    it "refuses a value without a choice" $
      parseReply (object ["model" .= ("m" :: Text)]) `shouldBe` Left "the response holds no choice"

    it "refuses a value that is not an object" $
      parseReply (String "no") `shouldBe` Left "the response is not a JSON object"

    it "names a call whose identifier is missing, and reads arguments sent as an object" $
      case parseReply argumentsAsObject of
        Left reason -> expectationFailure (show reason)
        Right reply -> case replyCalls reply of
          [call] -> do
            callId call `shouldBe` "call_1"
            decode (LBS.fromStrict (encodeUtf8 (callArguments call)))
              `shouldBe` Just (object ["x" .= (1 :: Int)])
          calls -> expectationFailure ("unexpected calls: " <> show calls)

  describe "replyTruncated" $ do
    it "is true only when the output stopped at the length limit" $ do
      replyTruncated expectedReply `shouldBe` False
      replyTruncated (expectedReply {replyFinishReason = Just "length"}) `shouldBe` True

  describe "replyLeft" $
    it "keeps the text, the reasoning, the calls and the finish reason for inspection" $
      replyLeft expectedReply
        `shouldBe` object
          [ "content" .= ("hello" :: Text)
          , "reasoning_content" .= ("because" :: Text)
          , "tool_calls" .= [object ["name" .= ("finish" :: Text), "arguments" .= ("{\"ok\":true}" :: Text)]]
          , "finish_reason" .= ("tool_calls" :: Text)
          ]

argumentsAsObject :: Value
argumentsAsObject =
  object
    [ "choices"
        .= [ object
               [ "message"
                   .= object
                     [ "content" .= ("" :: Text)
                     , "tool_calls"
                         .= [ object
                                [ "function"
                                    .= object
                                      [ "name" .= ("finish" :: Text)
                                      , "arguments" .= object ["x" .= (1 :: Int)]
                                      ]
                                ]
                            ]
                     ]
               , "finish_reason" .= ("tool_calls" :: Text)
               ]
           ]
    ]
