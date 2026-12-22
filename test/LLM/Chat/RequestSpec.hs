module LLM.Chat.RequestSpec (spec) where

import Data.Aeson (Value (..), decode, object, (.=))
import Data.Char (isAsciiLower)
import Data.List (nub, sort)
import Data.Aeson.Key qualified as K
import Data.Aeson.KeyMap qualified as KM
import Data.Map.Strict qualified as Map
import Data.ByteString.Lazy.Char8 qualified as LBS8
import Data.Text (Text)
import Data.Text qualified as T
import LLM.Chat
import Test.Hspec
import Test.QuickCheck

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
  optionsSpec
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

-- ---------------------------------------------------------------------------
-- Request options

orderedTool :: ToolDef
orderedTool =
  ToolDef "finish" "End." . orderedSchema $
    OrderedObject
      [ ("type", OrderedValue (String "object"))
      , ( "properties"
        , OrderedObject
            [ ("summary", OrderedValue (object ["type" .= ("string" :: Text)]))
            , ("confidence", OrderedValue (object ["type" .= ("number" :: Text)]))
            , ("alpha", OrderedValue (object ["type" .= ("string" :: Text)]))
            ]
        )
      , ("required", OrderedArray [OrderedValue (String "summary"), OrderedValue (String "alpha")])
      ]

bodyText :: LBS8.ByteString -> String
bodyText = LBS8.unpack

withTool :: ToolDef -> ModelRequest
withTool t = request {requestTools = [t], requestSampling = mempty, requestNoFallback = False}

keyOf :: Value -> Text -> Maybe Value
keyOf (Object o) k = KM.lookup (K.fromText k) o
keyOf _ _ = Nothing

optionsSpec :: Spec
optionsSpec = describe "request options" $ do
  it "writes the properties of a tool schema in the declared order" $
    bodyText (requestBody (withTool orderedTool))
      `shouldBe` "{\"model\":\"m\",\"messages\":[{\"role\":\"system\",\"content\":\"s\"},{\"role\":\"user\",\"content\":\"u\"}],"
        <> "\"tools\":[{\"type\":\"function\",\"function\":{\"name\":\"finish\",\"description\":\"End.\",\"parameters\":"
        <> "{\"type\":\"object\",\"properties\":{\"summary\":{\"type\":\"string\"},\"confidence\":{\"type\":\"number\"},\"alpha\":{\"type\":\"string\"}},\"required\":[\"summary\",\"alpha\"]}}}],"
        <> "\"tool_choice\":\"required\",\"parallel_tool_calls\":false,\"max_tokens\":256}"

  it "keeps a plain schema in alphabetical key order, as in 0.2.0.0" $
    bodyText (requestBody (withTool tool))
      `shouldBe` "{\"model\":\"m\",\"messages\":[{\"role\":\"system\",\"content\":\"s\"},{\"role\":\"user\",\"content\":\"u\"}],"
        <> "\"tools\":[{\"type\":\"function\",\"function\":{\"name\":\"finish\",\"description\":\"End the turn.\",\"parameters\":"
        <> "{\"properties\":{\"summary\":{\"type\":\"string\"}},\"type\":\"object\"}}}],"
        <> "\"tool_choice\":\"required\",\"parallel_tool_calls\":false,\"max_tokens\":256}"

  it "keeps the 0.2.0.0 body with the default options, with and without tools" $ do
    bodyText (requestBody request {requestTools = []})
      `shouldBe` "{\"model\":\"m\",\"messages\":[{\"role\":\"system\",\"content\":\"s\"},{\"role\":\"user\",\"content\":\"u\"}],\"tools\":[],\"max_tokens\":256,\"temperature\":0.2,\"top_p\":0.9,\"disable_fallbacks\":true}"
    bodyText (requestBody request)
      `shouldBe` "{\"model\":\"m\",\"messages\":[{\"role\":\"system\",\"content\":\"s\"},{\"role\":\"user\",\"content\":\"u\"}],"
        <> "\"tools\":[{\"type\":\"function\",\"function\":{\"name\":\"finish\",\"description\":\"End the turn.\",\"parameters\":{\"properties\":{\"summary\":{\"type\":\"string\"}},\"type\":\"object\"}}}],"
        <> "\"tool_choice\":\"required\",\"parallel_tool_calls\":false,\"max_tokens\":256,\"temperature\":0.2,\"top_p\":0.9,\"disable_fallbacks\":true}"
    requestBodyWith defaultRequestOptions request `shouldBe` requestBody request
    requestBodyWith defaultRequestOptions (request {requestTools = []}) `shouldBe` requestBody request {requestTools = []}

  it "writes each tool_choice form" $ do
    let choice c = keyOf' "tool_choice" (requestBodyWith defaultRequestOptions {optionsToolChoice = c} request)
        keyOf' k body = decode body >>= (`keyOf` k)
    choice ToolChoiceAuto `shouldBe` Just (String "auto")
    choice ToolChoiceNone `shouldBe` Just (String "none")
    choice ToolChoiceRequired `shouldBe` Just (String "required")
    choice (ToolChoiceFunction "finish")
      `shouldBe` Just (object ["type" .= ("function" :: Text), "function" .= object ["name" .= ("finish" :: Text)]])

  it "writes no tool_choice when the request has no tool, whatever the options" $
    bodyText (requestBodyWith defaultRequestOptions {optionsToolChoice = ToolChoiceNone, optionsParallelToolCalls = True} request {requestTools = []})
      `shouldNotSatisfy` ("tool_choice" `isInfixOfS`)

  it "writes parallel_tool_calls on and off" $ do
    let parallelCalls p = decode (requestBodyWith defaultRequestOptions {optionsParallelToolCalls = p} request) >>= (`keyOf` "parallel_tool_calls")
    parallelCalls True `shouldBe` Just (Bool True)
    parallelCalls False `shouldBe` Just (Bool False)

  it "writes response_format json_object" $
    bodyText (requestBodyWith defaultRequestOptions {optionsResponseFormat = Just ResponseJsonObject} (withTool tool) {requestTools = []})
      `shouldBe` "{\"model\":\"m\",\"messages\":[{\"role\":\"system\",\"content\":\"s\"},{\"role\":\"user\",\"content\":\"u\"}],\"tools\":[],\"response_format\":{\"type\":\"json_object\"},\"max_tokens\":256}"

  it "writes response_format json_schema with its name, strict flag and ordered schema" $ do
    let schema = orderedSchema (OrderedObject [("type", OrderedValue (String "object")), ("properties", OrderedObject [("b", OrderedValue (object [])), ("a", OrderedValue (object []))])])
        format strict = requestBodyWith defaultRequestOptions {optionsResponseFormat = Just (ResponseJsonSchema "answer" strict schema)} (withTool tool) {requestTools = []}
    bodyText (format True)
      `shouldBe` "{\"model\":\"m\",\"messages\":[{\"role\":\"system\",\"content\":\"s\"},{\"role\":\"user\",\"content\":\"u\"}],\"tools\":[],"
        <> "\"response_format\":{\"type\":\"json_schema\",\"json_schema\":{\"name\":\"answer\",\"strict\":true,\"schema\":{\"type\":\"object\",\"properties\":{\"b\":{},\"a\":{}}}}},\"max_tokens\":256}"
    (decode (format False) >>= (`keyOf` "response_format") >>= (`keyOf` "json_schema") >>= (`keyOf` "strict"))
      `shouldBe` Just (Bool False)

  it "writes the keys of an ordered schema in the declared order (property)" $
    property $ \names ->
      let keys = take 8 (nub [T.pack (take 6 (filter isAsciiLower n)) | n <- names, any isAsciiLower n])
          schema = orderedSchema (OrderedObject [(k, OrderedValue Null) | k <- keys])
          body = bodyText (requestBody (withTool (ToolDef "t" "d" schema)))
          positions = [length (fst (breakOnS ("\"" <> T.unpack k <> "\":null") body)) | k <- keys]
       in not (null keys) ==> positions == sort positions

isInfixOfS :: String -> String -> Bool
isInfixOfS needle hay = T.pack needle `T.isInfixOf` T.pack hay

breakOnS :: String -> String -> (String, String)
breakOnS needle = go []
  where
    go acc rest
      | take (length needle) rest == needle = (reverse acc, rest)
      | otherwise = case rest of
          [] -> (reverse acc, [])
          (c : cs) -> go (c : acc) cs
