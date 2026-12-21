module LLM.Chat.DecisionSpec (spec) where

import Data.Aeson (Value, decode, object, (.=))
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import LLM.Chat.Decision
import Test.Hspec

body :: DecisionRequest -> LBS.ByteString
body = decisionRequestBody

spec :: Spec
spec = describe "decisionRequestBody" $ do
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
