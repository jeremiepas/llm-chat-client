module LLM.Chat.EmbeddingSpec (spec) where

import Data.Aeson (Value, decode, object, (.=))
import Data.Aeson qualified as Aeson
import Data.Either (isLeft)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Data.Vector.Unboxed qualified as VU
import LLM.Chat.Embedding
import LLM.Chat.Tokens (Usage (..))
import Test.Hspec

respBody :: [Int] -> [[Double]] -> Value
respBody indices vectors =
  object
    [ "object" .= ("list" :: Text)
    , "data"
        .= Aeson.Array
          ( V.fromList
              [ object
                  [ "object" .= ("embedding" :: Text)
                  , "index" .= index
                  , "embedding" .= vector
                  ]
              | (index, vector) <- zip indices vectors
              ]
          )
    ]

spec :: Spec
spec = do
  describe "embeddingRequestBody" $
    it "writes the model and the inputs" $
      decode (embeddingRequestBody (EmbeddingRequest "embed-model" ["a", "b"]))
        `shouldBe` Just (object ["model" .= ("embed-model" :: Text), "input" .= (["a", "b"] :: [Text])])

  describe "parseEmbeddingsResponse" $ do
    let n = 3

    it "returns vectors in input order for an in-order response" $ do
      let response = respBody [0, 1, 2] [[1], [2], [3]]
          expected = Right (map VU.singleton [1, 2, 3]) :: Either Text [VU.Vector Double]
      parseEmbeddingsResponse n response `shouldBe` expected

    it "sorts by index when data arrives out of order" $ do
      let response = respBody [2, 0, 1] [[3], [1], [2]]
          expected = Right (map VU.singleton [1, 2, 3]) :: Either Text [VU.Vector Double]
      parseEmbeddingsResponse n response `shouldBe` expected

    it "rejects indices that are not a permutation of [0..n-1]" $
      parseEmbeddingsResponse n (respBody [0, 1, 1] [[1], [2], [3]]) `shouldSatisfy` isLeft

    it "rejects a wrong-arity data array" $
      parseEmbeddingsResponse n (respBody [0, 1] [[1], [2]]) `shouldSatisfy` isLeft

    it "rejects a response without a data key" $
      parseEmbeddingsResponse n (object ["object" .= ("list" :: Text)]) `shouldSatisfy` isLeft

    it "rejects an item missing the embedding array" $
      let response =
            object
              [ "data"
                  .= Aeson.Array
                    (V.fromList [object ["object" .= ("embedding" :: Text), "index" .= (0 :: Int)]])
              ]
       in parseEmbeddingsResponse 1 response `shouldSatisfy` isLeft

    it "rejects an item missing the index field" $
      let response =
            object
              [ "data"
                  .= Aeson.Array
                    ( V.fromList
                        [object ["object" .= ("embedding" :: Text), "embedding" .= [1.0 :: Double]]]
                    )
              ]
       in parseEmbeddingsResponse 1 response `shouldSatisfy` isLeft

    it "accepts a singleton batch and an empty batch" $ do
      parseEmbeddingsResponse 1 (respBody [0] [[7.5]])
        `shouldBe` (Right [VU.fromList [7.5]] :: Either Text [VU.Vector Double])
      parseEmbeddingsResponse 0 (object ["data" .= Aeson.Array V.empty])
        `shouldBe` (Right [] :: Either Text [VU.Vector Double])

    it "rejects non-numeric entries inside an embedding array" $
      let response =
            object
              [ "data"
                  .= Aeson.Array
                    ( V.fromList
                        [ object
                            [ "object" .= ("embedding" :: Text)
                            , "index" .= (0 :: Int)
                            , "embedding" .= [Aeson.Number 1.0, Aeson.String "x"]
                            ]
                        ]
                    )
              ]
       in parseEmbeddingsResponse 1 response `shouldSatisfy` isLeft

  describe "parseEmbeddingReply" $
    it "also reads the token usage" $
      let response =
            object
              [ "data" .= Aeson.Array (V.fromList [object ["index" .= (0 :: Int), "embedding" .= [1.5 :: Double]]])
              , "usage" .= object ["prompt_tokens" .= (3 :: Int), "total_tokens" .= (3 :: Int)]
              ]
       in parseEmbeddingReply 1 response
            `shouldBe` Right
              ( EmbeddingReply
                  [VU.singleton 1.5]
                  (Just (Usage (Just 3) Nothing (Just 3)))
              )

  describe "truncateForEmbedding" $ do
    let budget512 = 384 :: Int

    it "leaves a short text unchanged" $
      truncateForEmbedding 512 "hello world" `shouldBe` "hello world"

    it "leaves a text at exactly the word budget unchanged" $ do
      let text = T.unwords (replicate budget512 "w")
      truncateForEmbedding 512 text `shouldBe` text

    it "truncates an over-budget text to the word budget, keeping the prefix" $ do
      let text = T.unwords (map (T.pack . show) [1 .. 1000 :: Int])
      T.words (truncateForEmbedding 512 text)
        `shouldBe` map (T.pack . show) [1 .. budget512]

    it "disables truncation for zero or a negative budget" $ do
      let text = T.unwords (replicate 10000 "w")
      truncateForEmbedding 0 text `shouldBe` text
      truncateForEmbedding (-1) text `shouldBe` text

    it "keeps at least one word for a tiny positive budget" $
      truncateForEmbedding 1 "alpha beta gamma" `shouldBe` "alpha"

  describe "cosine similarity" $ do
    it "is one for parallel vectors and zero for orthogonal or zero vectors" $ do
      cosineSimilarity [1, 0] [2, 0] `shouldBe` 1
      cosineSimilarity [1, 0] [0, 1] `shouldBe` 0
      cosineSimilarity [0, 0] [1, 1] `shouldBe` 0
      cosineSimilarity [1, 2] [1, 2, 3] `shouldBe` 0
      cosineSimilarity [] [] `shouldBe` 0

    it "agrees with the unboxed version" $ do
      let a = VU.fromList [1.0, 2.0, 3.0]
          b = VU.fromList [3.0, 2.0, 1.0]
      cosineSimilarityU a b `shouldBe` cosineSimilarity (VU.toList a) (VU.toList b)
      cosineSimilarityU a (VU.fromList [1.0]) `shouldBe` 0
