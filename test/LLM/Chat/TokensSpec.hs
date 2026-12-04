module LLM.Chat.TokensSpec (spec) where

import Data.Text qualified as T
import LLM.Chat.Tokens
import Test.Hspec
import Test.QuickCheck

spec :: Spec
spec = do
  describe "CharsPerToken" $ do
    it "refuses a ratio that is not above zero" $ do
      mkCharsPerToken 0 `shouldBe` Nothing
      mkCharsPerToken (-1) `shouldBe` Nothing
      mkCharsPerToken (0 / 0) `shouldBe` Nothing
      mkCharsPerToken (1 / 0) `shouldBe` Nothing

    it "keeps a positive finite ratio" $
      fmap charsPerTokenValue (mkCharsPerToken 4) `shouldBe` Just 4

  describe "estimateTokens" $ do
    it "rounds up, so an estimate never promises more room than there is" $
      case mkCharsPerToken 4 of
        Nothing -> expectationFailure "a positive ratio was refused"
        Just ratio -> do
          estimateTokens ratio "" `shouldBe` 0
          estimateTokens ratio "abcd" `shouldBe` 1
          estimateTokens ratio "abcde" `shouldBe` 2

    it "never estimates fewer tokens for a longer text" $
      property $ \(Positive r) a b ->
        case mkCharsPerToken r of
          Nothing -> discard
          Just ratio -> estimateTokens ratio (T.pack a) <= estimateTokens ratio (T.pack (a <> b))

  describe "Usage" $ do
    it "adds the counts it has and keeps a count that only one side has" $ do
      addUsage (Usage (Just 3) Nothing (Just 5)) (Usage (Just 4) (Just 2) Nothing)
        `shouldBe` Usage (Just 7) (Just 2) (Just 5)

    it "uses the reported total when there is one, and sums the parts otherwise" $ do
      usageTotal (Usage (Just 3) (Just 2) (Just 9)) `shouldBe` 9
      usageTotal (Usage (Just 3) (Just 2) Nothing) `shouldBe` 5
      usageTotal emptyUsage `shouldBe` 0
