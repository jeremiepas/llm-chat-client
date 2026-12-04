-- | Requests and answers for OpenAI-compatible embedding endpoints, together
-- with the small vector operations a caller usually needs.
--
-- The response parser validates the @index@ contract before trusting the
-- order of the vectors: every item carries an integer index, the indices form
-- a permutation of @[0 .. n-1]@, and there is exactly one item per input.
module LLM.Chat.Embedding
  ( -- * Requests
    EmbeddingRequest (..)
  , embeddingRequestBody
    -- * Answers
  , EmbeddingReply (..)
  , parseEmbeddingsResponse
  , parseEmbeddingReply
    -- * Input preparation and similarity
  , truncateForEmbedding
  , cosineSimilarity
  , cosineSimilarityU
  ) where

import Data.Aeson (Value (..), encode, object, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy qualified as LBS
import Data.List (sortBy)
import Data.Ord (comparing)
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Data.Vector.Unboxed qualified as VU
import LLM.Chat.Tokens (Usage (..))

-- | One embedding request: the model to call and the texts to embed. The
-- response has one vector per text, in the same order.
data EmbeddingRequest = EmbeddingRequest
  { embeddingModel :: Text
  -- ^ The model that turns texts into vectors.
  , embeddingInput :: [Text]
  -- ^ The texts to embed, in the order of the vectors that are returned.
  }
  deriving stock (Eq, Show)

-- | The JSON body of an embedding request.
embeddingRequestBody :: EmbeddingRequest -> LBS.ByteString
embeddingRequestBody request =
  encode
    ( object
        [ "model" .= embeddingModel request
        , "input" .= embeddingInput request
        ]
    )

-- | What an embedding endpoint answered: one vector per submitted text, and
-- the token usage when the endpoint reports it.
data EmbeddingReply = EmbeddingReply
  { embeddingVectors :: [VU.Vector Double]
  -- ^ One vector per submitted text, in input order.
  , embeddingUsage :: Maybe Usage
  -- ^ The token usage the endpoint reported, when it reported one.
  }
  deriving stock (Eq, Show)

-- | Read a batch embedding answer. The first argument is the number of texts
-- that were submitted. Vectors come back in input order even when the server
-- sends the items in another order.
parseEmbeddingsResponse :: Int -> Value -> Either Text [VU.Vector Double]
parseEmbeddingsResponse n value = embeddingVectors <$> parseEmbeddingReply n value

-- | Read a batch embedding answer into its vectors and its token usage.
parseEmbeddingReply :: Int -> Value -> Either Text EmbeddingReply
parseEmbeddingReply n value = do
  object' <- asObject value "response"
  dataValue <- maybe (Left (missingDataMsg value)) Right (KeyMap.lookup "data" object')
  items <- asArray dataValue "data"
  let itemList = V.toList items
  if length itemList /= n
    then Left (arityMsg (length itemList))
    else do
      indexed <- mapM parseEmbeddingItem itemList
      let sorted = sortBy (comparing fst) indexed
      if map fst sorted /= [0 .. n - 1]
        then Left "embedding response 'data' indices are not a permutation of [0..n-1]"
        else
          Right
            EmbeddingReply
              { embeddingVectors = map snd sorted
              , embeddingUsage = usageOf object'
              }
  where
    missingDataMsg val = T.pack ("no 'data' in response: " <> take 200 (show val))
    arityMsg got =
      T.pack
        ("embedding response arity mismatch: expected " ++ show n ++ " items, got " ++ show got)

-- | Parse one @data@ item into its @(index, vector)@ pair.
parseEmbeddingItem :: Value -> Either Text (Int, VU.Vector Double)
parseEmbeddingItem item = do
  itemObject <- asObject item "data item"
  indexValue <-
    maybe
      (Left "missing 'index' in embedding data item")
      Right
      (KeyMap.lookup "index" itemObject)
  index <- indexToInt indexValue
  embeddingValue <-
    maybe
      (Left "no 'embedding' array in data item")
      Right
      (KeyMap.lookup "embedding" itemObject)
  vector <- asArray embeddingValue "embedding"
  values <- mapM numToDouble (V.toList vector)
  Right (index, VU.fromList values)

-- | Read the integer @index@ field of a JSON number.
indexToInt :: Value -> Either Text Int
indexToInt (Number x) = Right (round x)
indexToInt other = Left (T.pack ("non-integer 'index' in embedding data item: " ++ show other))

-- | Read one number of an embedding vector.
numToDouble :: Value -> Either Text Double
numToDouble (Number x) = Right (realToFrac x)
numToDouble other = Left (T.pack ("non-numeric value in embedding array: " ++ show other))

-- | Require a JSON object.
asObject :: Value -> String -> Either Text AesonObject
asObject (Object o) _ = Right o
asObject other what = Left (T.pack ("embedding " ++ what ++ " is not a JSON object: " ++ show other))

-- | Alias for the object type, kept local so the import list stays small.
type AesonObject = KeyMap.KeyMap Value

-- | Require a JSON array.
asArray :: Value -> String -> Either Text (V.Vector Value)
asArray (Array a) _ = Right a
asArray other what = Left (T.pack ("embedding " ++ what ++ " is not a JSON array: " ++ show other))

-- | Read the top-level @usage@ object, when it is present.
usageOf :: AesonObject -> Maybe Usage
usageOf object' = case KeyMap.lookup "usage" object' of
  Just (Object usage) ->
    Just
      Usage
        { usagePromptTokens = intField usage "prompt_tokens"
        , usageCompletionTokens = intField usage "completion_tokens"
        , usageTotalTokens = intField usage "total_tokens"
        }
  _ -> Nothing
  where
    intField usage name = case KeyMap.lookup name usage of
      Just (Number n) -> toBoundedInteger n
      _ -> Nothing

-- | Keep at most an estimated number of tokens from the start of a text.
-- A value of zero or less disables truncation. The estimate uses a word
-- heuristic of about 1.33 tokens per whitespace word, so this is a coarse
-- guard rather than a real tokenizer.
truncateForEmbedding :: Int -> Text -> Text
truncateForEmbedding maxTokens text
  | maxTokens <= 0 = text
  | otherwise =
      let wordBudget = max 1 (floor (fromIntegral maxTokens / tokensPerWord :: Double))
          words' = T.words text
       in if length words' <= wordBudget
            then text
            else T.unwords (take wordBudget words')

-- | Tokens per whitespace word used by 'truncateForEmbedding'.
tokensPerWord :: Double
tokensPerWord = 1.33

-- | Cosine similarity between two lists of numbers. It is zero when the
-- lengths differ, either vector is empty, or either vector is all zeroes.
cosineSimilarity :: [Double] -> [Double] -> Double
cosineSimilarity a b
  | length a /= length b = 0
  | null a = 0
  | otherwise =
      let dot = sum (zipWith (*) a b)
          normA = sqrt (sum (map (\x -> x * x) a))
          normB = sqrt (sum (map (\x -> x * x) b))
       in if normA == 0 || normB == 0
            then 0
            else dot / (normA * normB)

-- | Cosine similarity over unboxed vectors, the representation used by the
-- embedding client.
cosineSimilarityU :: VU.Vector Double -> VU.Vector Double -> Double
cosineSimilarityU a b
  | VU.length a /= VU.length b = 0
  | VU.null a = 0
  | otherwise =
      let dot = VU.sum (VU.zipWith (*) a b)
          normA = sqrt (VU.sum (VU.map (\x -> x * x) a))
          normB = sqrt (VU.sum (VU.map (\x -> x * x) b))
       in if normA == 0 || normB == 0
            then 0
            else dot / (normA * normB)
