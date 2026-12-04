-- | Size estimates and token usage.
--
-- A size is estimated from the number of characters in a text and a ratio of
-- characters per token. The count a server reports is kept next to the
-- estimate so a caller can compare the two and adjust the ratio.
module LLM.Chat.Tokens
  ( -- * Size estimates
    CharsPerToken
  , mkCharsPerToken
  , charsPerTokenValue
  , defaultCharsPerToken
  , estimateTokens
    -- * Token usage
  , Usage (..)
  , emptyUsage
  , addUsage
  , usageTotal
  ) where

import Data.Text (Text)
import Data.Text qualified as T

-- | How many characters one token holds on average. Strictly positive and
-- finite.
newtype CharsPerToken = CharsPerToken Double
  deriving stock (Eq, Ord, Show)

-- | Build a ratio. Returns 'Nothing' when the value is zero, negative,
-- infinite or not a number.
mkCharsPerToken :: Double -> Maybe CharsPerToken
mkCharsPerToken x
  | isNaN x || isInfinite x || x <= 0 = Nothing
  | otherwise = Just (CharsPerToken x)

-- | The value of a ratio.
charsPerTokenValue :: CharsPerToken -> Double
charsPerTokenValue (CharsPerToken x) = x

-- | A ratio suitable when nothing else is known. It is a rough figure for
-- English prose and source code, not a tokenizer.
defaultCharsPerToken :: CharsPerToken
defaultCharsPerToken = CharsPerToken 3.5

-- | Estimate the number of tokens in a text, rounded up so that an estimate
-- never promises more room than there is.
estimateTokens :: CharsPerToken -> Text -> Int
estimateTokens (CharsPerToken ratio) text = ceiling (fromIntegral (T.length text) / ratio)

-- | The token counts an endpoint reports for one request.
data Usage = Usage
  { usagePromptTokens :: Maybe Int
  -- ^ Tokens in the prompt, when the endpoint reports them.
  , usageCompletionTokens :: Maybe Int
  -- ^ Tokens in the completion, when the endpoint reports them.
  , usageTotalTokens :: Maybe Int
  -- ^ Total tokens, when the endpoint reports them.
  }
  deriving stock (Eq, Show)

-- | A usage record in which no count is known.
emptyUsage :: Usage
emptyUsage = Usage Nothing Nothing Nothing

-- | Add two usage records field by field. A missing count is treated as zero
-- only when the other record has one.
addUsage :: Usage -> Usage -> Usage
addUsage left right =
  Usage
    { usagePromptTokens = addField usagePromptTokens
    , usageCompletionTokens = addField usageCompletionTokens
    , usageTotalTokens = addField usageTotalTokens
    }
  where
    addField field = case (field left, field right) of
      (Nothing, value) -> value
      (value, Nothing) -> value
      (Just a, Just b) -> Just (a + b)

-- | The total number of tokens in a usage record. When the endpoint gave a
-- total that number is used; otherwise prompt and completion are summed, and
-- a missing part counts as zero.
usageTotal :: Usage -> Int
usageTotal usage = case usageTotalTokens usage of
  Just total -> total
  Nothing -> maybe 0 id (usagePromptTokens usage) + maybe 0 id (usageCompletionTokens usage)
