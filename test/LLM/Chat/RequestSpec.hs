module LLM.Chat.RequestSpec (spec) where

import Data.Aeson (Value (..), decode, object, (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.Map.Strict qualified as Map
import Data.ByteString.Lazy.Char8 qualified as LBS8
import Data.Text (Text)
import Data.Text qualified as T
import LLM.Chat
import Test.Hspec

parameters :: Value
parameters =
  object
    [ "type" .= ("object" :: Text)
    , "properties" .= object ["summary" .= object ["type" .= ("string" :: Text)]]
    ]

tool :: ToolDef
tool = ToolDef "finish" "End the turn." parameters

request :: ModelRequest
request =
  ModelRequest
    { requestModel = "m"
    , requestMessages = [SystemMessage "s", UserMessage "u"]
    , requestTools = [tool]
    , requestSampling =
        Map.fromList
          [ ("temperature", Number 0.2)
          , ("top_p", Number 0.9)
          , ("model", String "another")
          , ("max_tokens", Number 99)
          ]
    , requestThinking = True
    , requestMaxTokens = 256
    , requestNoFallback = True
    }

bodyValue :: ModelRequest -> Maybe Value
bodyValue = decode . requestBody

spec :: Spec
spec = do
  describe "requestBody" $ do
    it "writes the model, the messages and the tool declaration" $
      bodyValue request
        `shouldBe` Just
          ( object
              [ "model" .= ("m" :: Text)
              , "messages"
                  .= [ object ["role" .= ("system" :: Text), "content" .= ("s" :: Text)]
                     , object ["role" .= ("user" :: Text), "content" .= ("u" :: Text)]
                     ]
              , "tools"
                  .= [ object
                         [ "type" .= ("function" :: Text)
                         , "function"
                             .= object
                               [ "name" .= ("finish" :: Text)
                               , "description" .= ("End the turn." :: Text)
                               , "parameters" .= parameters
                               ]
                         ]
                     ]
              , "tool_choice" .= ("required" :: Text)
              , "parallel_tool_calls" .= False
              , "max_tokens" .= (256 :: Int)
              , "temperature" .= (0.2 :: Double)
              , "top_p" .= (0.9 :: Double)
              , "disable_fallbacks" .= True
              ]
          )

    it "does not let a sampling preset write a reserved field" $
      case bodyValue request of
        Nothing -> expectationFailure "the request body is not JSON"
        Just (Object object') -> do
          KM.lookup "model" object' `shouldBe` Just (String "m")
          KM.lookup "max_tokens" object' `shouldBe` Just (Number 256)
          KM.member "response_format" object' `shouldBe` False
        Just other -> expectationFailure ("the request body is not an object: " <> show other)

    it "omits the tool-choice fields when there is no tool" $
      case bodyValue (request {requestTools = []}) of
        Nothing -> expectationFailure "the request body is not JSON"
        Just (Object object') -> do
          KM.member "tool_choice" object' `shouldBe` False
          KM.member "parallel_tool_calls" object' `shouldBe` False
        Just other -> expectationFailure ("the request body is not an object: " <> show other)

    it "asks for no reasoning when thinking is off, and says nothing when it is on" $ do
      case bodyValue (request {requestThinking = False}) of
        Nothing -> expectationFailure "the request body is not JSON"
        Just (Object object') -> KM.lookup "reasoning_effort" object' `shouldBe` Just (String "none")
        Just other -> expectationFailure ("the request body is not an object: " <> show other)
      case bodyValue request of
        Nothing -> expectationFailure "the request body is not JSON"
        Just (Object object') -> KM.member "reasoning_effort" object' `shouldBe` False
        Just other -> expectationFailure ("the request body is not an object: " <> show other)

    it "A reasoning effort passes through" $
      case bodyValue (request {requestSampling = Map.fromList [("reasoning_effort", String "low"), ("top_k", Number 20)]}) of
        Just (Object object') -> do
          KM.lookup "reasoning_effort" object' `shouldBe` Just (String "low")
          KM.lookup "top_k" object' `shouldBe` Just (Number 20)
        other -> expectationFailure ("unexpected body: " <> show other)

    it "Thinking off wins over the sampling map" $ do
      let body = requestBody (request {requestThinking = False, requestSampling = Map.fromList [("reasoning_effort", String "low")]})
      length (T.breakOnAll "reasoning_effort" (T.pack (LBS8.unpack body))) `shouldBe` 1
      case decode body of
        Just (Object object') -> KM.lookup "reasoning_effort" object' `shouldBe` Just (String "none")
        other -> expectationFailure ("unexpected body: " <> show other)

  describe "estimateRequest" $
    it "is positive, and grows with the texts of the request" $
      case mkCharsPerToken 4 of
        Nothing -> expectationFailure "a positive ratio was refused"
        Just ratio -> do
          estimateRequest ratio request `shouldSatisfy` (> 0)
          estimateRequest ratio (request {requestMessages = requestMessages request <> [UserMessage "a longer message"]})
            `shouldSatisfy` (> estimateRequest ratio request)
