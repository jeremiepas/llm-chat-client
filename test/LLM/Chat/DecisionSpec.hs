module LLM.Chat.DecisionSpec (spec) where

import Data.Aeson (Value (..), decode, object, (.=))
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import LLM.Chat.Tokens (Usage (..))
import LLM.Chat.Decision
import Test.Hspec

body :: DecisionRequest -> LBS.ByteString
body = decisionRequestBody

spec :: Spec
spec = do
  encoding
  reading

encoding :: Spec
encoding = describe "decisionRequestBody" $ do
  it "A choice question is encoded" $
    body
      DecisionRequest
        { decisionModel = "d1"
        , decisionState = StateText "User said: hello"
        , decisionFiles = []
        , decisionQuestions =
            [("route", Question "Which action?" (ChoiceOf [("answer_directly", Just "Small talk"), ("stop_task", Nothing)]))]
        }
      `shouldBe` "{\"model\":\"d1\",\"state\":\"User said: hello\",\"questions\":{\"route\":{\"type\":\"choice\",\"instructions\":\"Which action?\",\"criteria\":{\"answer_directly\":\"Small talk\",\"stop_task\":null}}}}"

  it "A JSON state, a file, a score and a noul question are encoded" $ do
    let file = dataUrl "image/png" (BS.pack [1, 2, 3])
        request =
          DecisionRequest "d1" (StateJson (object ["turn" .= (3 :: Int)])) [file]
            [("level", Question "How much?" (ScoreOf ["low", "high"])), ("angry", Question "Angry?" (Noul Nothing))]
    file `shouldBe` "data:image/png;base64,AQID"
    body request
      `shouldBe` "{\"model\":\"d1\",\"state\":{\"turn\":3},\"files\":[\"data:image/png;base64,AQID\"],\"questions\":{\"level\":{\"type\":\"score\",\"instructions\":\"How much?\",\"criteria\":[\"low\",\"high\"]},\"angry\":{\"type\":\"noul\",\"instructions\":\"Angry?\"}}}"
    (decode (body request) :: Maybe Value) `shouldSatisfy` (/= Nothing)

  it "writes null for no state and the true and false descriptions of a noul question" $
    body (DecisionRequest "d1" StateNull [] [("q", Question "?" (Noul (Just ("yes" :: Text, "no"))))])
      `shouldBe` "{\"model\":\"d1\",\"state\":null,\"questions\":{\"q\":{\"type\":\"noul\",\"instructions\":\"?\",\"criteria\":{\"true\":\"yes\",\"false\":\"no\"}}}}"

asked :: DecisionRequest
asked =
  DecisionRequest "d1" StateNull []
    [ ("route", Question "?" (ChoiceOf [("billing", Nothing), ("tech", Nothing), ("other", Nothing)]))
    , ("angry", Question "?" (Noul Nothing))
    , ("urgency", Question "?" (ScoreOf ["now", "soon", "today", "later"]))
    ]

documented :: Value
documented = case decode
  "{\"model\":\"d1\",\"answers\":{\
  \\"route\":{\"type\":\"choice\",\"choice\":\"billing\",\"probabilities\":{\"billing\":0.9997,\"tech\":0.0002,\"other\":0.0001},\"confidence\":0.9997},\
  \\"angry\":{\"type\":\"noul\",\"noul\":0.6328},\
  \\"urgency\":{\"type\":\"score\",\"score\":2.0858,\"legend\":{\"0\":\"now\",\"1\":\"soon\",\"2\":\"today\",\"3\":\"later\"},\
  \\"probabilities\":{\"0\":0.1,\"1\":0.1,\"2\":0.7,\"3\":0.1},\"confidence\":0.7}},\
  \\"usage\":{\"input_tokens\":239,\"output_tokens\":0}}" of
  Just value -> value
  Nothing -> Null

reading :: Spec
reading = describe "parseDecisionReply" $ do
  it "The documented reply is read" $
    case parseDecisionReply asked documented of
      Left reason -> expectationFailure (show reason)
      Right reply -> do
        decisionReplyModel reply `shouldBe` Just "d1"
        Map.lookup "route" (decisionAnswers reply)
          `shouldBe` Just (ChoiceAnswer "billing" (Map.fromList [("billing", 0.9997), ("tech", 0.0002), ("other", 0.0001)]) 0.9997)
        Map.lookup "angry" (decisionAnswers reply) `shouldBe` Just (NoulAnswer 0.6328)
        case Map.lookup "urgency" (decisionAnswers reply) of
          Just (ScoreAnswer score legend levelProbabilities _) -> do
            score `shouldBe` 2.0858
            Map.lookup 2 legend `shouldBe` Just "today"
            Map.size levelProbabilities `shouldBe` 4
          other -> expectationFailure (show other)
        fmap usagePromptTokens (decisionUsage reply) `shouldBe` Just (Just 239)
        fmap usageCompletionTokens (decisionUsage reply) `shouldBe` Just (Just 0)

  it "A missing answer is named" $
    case decode "{\"answers\":{\"route\":{\"type\":\"noul\",\"noul\":0.1}}}" of
      Just value ->
        parseDecisionReply (DecisionRequest "d1" StateNull [] [("route", Question "?" (Noul Nothing)), ("angry", Question "?" (Noul Nothing))]) value
          `shouldSatisfy` either ("angry" `T.isInfixOf`) (const False)
      Nothing -> expectationFailure "fixture"

  it "An answer without a type is read by its question" $
    case decode "{\"answers\":{\"q\":{\"noul\":0.2}}}" of
      Just value ->
        fmap decisionAnswers (parseDecisionReply (DecisionRequest "d1" StateNull [] [("q", Question "?" (Noul Nothing))]) value)
          `shouldBe` Right (Map.fromList [("q", NoulAnswer 0.2)])
      Nothing -> expectationFailure "fixture"

  it "names the missing confidence of a choice answer" $
    case decode "{\"answers\":{\"q\":{\"type\":\"choice\",\"choice\":\"a\",\"probabilities\":{\"a\":1}}}}" of
      Just value ->
        parseDecisionReply (DecisionRequest "d1" StateNull [] [("q", Question "?" (ChoiceOf [("a", Nothing)]))]) value
          `shouldSatisfy` either ("confidence" `T.isInfixOf`) (const False)
      Nothing -> expectationFailure "fixture"

  it "refuses a reply that is not an object" $
    parseDecisionReply asked (String "x") `shouldSatisfy` either (const True) (const False)
