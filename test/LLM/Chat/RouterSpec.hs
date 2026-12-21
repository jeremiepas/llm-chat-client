module LLM.Chat.RouterSpec (spec) where

import Data.Aeson (decode)
import LLM.Chat.Router
import Test.Hspec

spec :: Spec
spec = describe "parseRouterModels" $ do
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
