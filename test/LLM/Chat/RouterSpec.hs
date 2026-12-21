module LLM.Chat.RouterSpec (spec) where

import Data.Aeson (decode)
import Data.Text qualified as T
import LLM.Chat.Client
import LLM.Chat.FakeHttp
import LLM.Chat.Router
import Test.Hspec

spec :: Spec
spec = do
  parsing
  calls

parsing :: Spec
parsing = describe "parseRouterModels" $ do
  it "Model statuses are read" $
    (decode "{\"data\":[{\"id\":\"a\",\"status\":{\"value\":\"loaded\"}},{\"id\":\"b\",\"status\":{\"value\":\"unloaded\",\"failed\":true,\"exit_code\":1}},{\"id\":\"c\",\"status\":{\"value\":\"incomplete\"}}]}" >>= either (const Nothing) Just . parseRouterModels)
      `shouldBe` Just
        [ RouterModel "a" (Just StatusLoaded) False Nothing
        , RouterModel "b" (Just StatusUnloaded) True (Just 1)
        , RouterModel "c" (Just (StatusOther "incomplete")) False Nothing
        ]
  it "gives status Nothing to a model without status" $
    (decode "{\"data\":[{\"id\":\"a\"}]}" >>= either (const Nothing) Just . parseRouterModels)
      `shouldBe` Just [RouterModel "a" Nothing False Nothing]

failing :: Int -> Reply
failing status = Reply status [] (Whole "{\"error\":{\"message\":\"model not found\"}}")

calls :: Spec
calls = describe "router calls" $ do
  it "Model statuses are read" $
    withFakeHttp (jsonReply "{\"data\":[{\"id\":\"a\",\"status\":{\"value\":\"loaded\"}}]}") $ \endpoint received -> do
      client <- newClient endpoint {endpointBaseUrl = endpointBaseUrl endpoint <> "/v1"}
      result <- listRouterModels client
      sent <- received
      (receivedMethod sent, receivedPath sent) `shouldBe` ("GET", "/models")
      result `shouldBe` Right [RouterModel "a" (Just StatusLoaded) False Nothing]
  it "Unloading sends the model name to the root path" $
    withFakeHttp (jsonReply "{\"success\": true}") $ \endpoint received -> do
      client <- newClient endpoint {endpointBaseUrl = endpointBaseUrl endpoint <> "/v1"}
      result <- unloadRouterModel client "d1"
      sent <- received
      (receivedMethod sent, receivedPath sent, receivedBody sent) `shouldBe` ("POST", "/models/unload", "{\"model\":\"d1\"}")
      result `shouldBe` Right ()
  it "A refused load is a failure" $
    withFakeHttp (failing 404) $ \endpoint _ -> do
      client <- newClient endpoint
      result <- loadRouterModel client "d1"
      case result of
        Left (CallRefused 404 _ message) -> message `shouldSatisfy` T.isInfixOf "model not found"
        other -> expectationFailure (show other)
  it "treats {\"success\": false} with status 200 as CallBadAnswer" $
    withFakeHttp (jsonReply "{\"success\": false}") $ \endpoint _ -> do
      client <- newClient endpoint
      result <- loadRouterModel client "d1"
      case result of
        Left (CallBadAnswer _) -> pure ()
        other -> expectationFailure (show other)
