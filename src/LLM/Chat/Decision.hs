-- | Requests and replies of the llama.cpp decision endpoint @POST \/v1\/systemone@: one small model
-- answers several typed questions about a state in a single pass.
--
-- The facts here are read from the llama.cpp server of build b12129. A LiteLLM proxy passes
-- decisions that carry no files; it does not pass decisions with @files@, which a llama.cpp server
-- reached directly accepts.
--
-- This module has no IO. The call is 'LLM.Chat.Client.decide'. Questions and options are lists
-- and are written in the order given, because a model may read options in order.
module LLM.Chat.Decision
  ( -- * Requests
    DecisionState (..)
  , Criteria (..)
  , Question (..)
  , DecisionRequest (..)
  , decisionRequestBody
  , dataUrl
    -- * Replies
  , Answer (..)
  , DecisionReply (..)
  , parseDecisionReply
  ) where

import Control.Monad ((>=>))
import Data.Aeson (Value (..))
import Data.Aeson.Encoding (Encoding, encodingToLazyByteString)
import Data.Aeson.Encoding qualified as E
import Data.Aeson.Key qualified as K
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString.Base64 qualified as B64
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Scientific (toBoundedInteger, toRealFloat)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8)
import LLM.Chat.Tokens (Usage (..))
import Text.Read (readMaybe)

-- | What the questions are about.
data DecisionState
  = -- | A text, written as a JSON string.
    StateText Text
  | -- | A JSON value, written as it is.
    StateJson Value
  | -- | No state, written as @null@.
    StateNull
  deriving stock (Eq, Show)

-- | What a question asks for.
data Criteria
  = -- | Pick one option. Each option has an optional description, and keeps its place.
    ChoiceOf [(Text, Maybe Text)]
  | -- | Place the state on a scale: the description of each level, lowest first.
    ScoreOf [Text]
  | -- | A yes or no question: the probability of yes. The descriptions of @true@ and @false@, when
    -- given.
    Noul (Maybe (Text, Text))
  deriving stock (Eq, Show)

-- | One question: its instructions and what it asks for.
data Question = Question
  { questionInstructions :: Text
  -- ^ What to decide, as text.
  , questionCriteria :: Criteria
  -- ^ The type of the question and its options or levels.
  }
  deriving stock (Eq, Show)

-- | A decision request.
data DecisionRequest = DecisionRequest
  { decisionModel :: Text
  -- ^ The model name.
  , decisionState :: DecisionState
  -- ^ What the questions are about.
  , decisionFiles :: [Text]
  -- ^ Data URLs of files, see 'dataUrl'. Written only when there is at least one.
  , decisionQuestions :: [(Text, Question)]
  -- ^ The questions by identifier, in the order given.
  }
  deriving stock (Eq, Show)

-- | The body of @POST \/v1\/systemone@ for a request.
decisionRequestBody :: DecisionRequest -> LBS.ByteString
decisionRequestBody = encodingToLazyByteString . requestEncoding

requestEncoding :: DecisionRequest -> Encoding
requestEncoding request =
  E.pairs
    ( E.pair "model" (E.text (decisionModel request))
        <> E.pair "state" stateEncoding
        <> (if null (decisionFiles request) then mempty else E.pair "files" (E.list E.text (decisionFiles request)))
        <> E.pair "questions" (E.pairs (foldMap questionPair (decisionQuestions request)))
    )
  where
    stateEncoding = case decisionState request of
      StateText text -> E.text text
      StateJson value -> E.value value
      StateNull -> E.null_
    questionPair (name, question) = E.pair (K.fromText name) (questionEncoding question)

questionEncoding :: Question -> Encoding
questionEncoding (Question instructions criteria) =
  E.pairs
    ( E.pair "type" (E.text kind)
        <> E.pair "instructions" (E.text instructions)
        <> foldMap (E.pair "criteria") encodedCriteria
    )
  where
    (kind, encodedCriteria) = case criteria of
      ChoiceOf options ->
        ( "choice"
        , Just (E.pairs (foldMap (\(name, description) -> E.pair (K.fromText name) (maybe E.null_ E.text description)) options))
        )
      ScoreOf levels -> ("score", Just (E.list E.text levels))
      Noul Nothing -> ("noul", Nothing)
      Noul (Just (whenTrue, whenFalse)) ->
        ("noul", Just (E.pairs (E.pair "true" (E.text whenTrue) <> E.pair "false" (E.text whenFalse))))

-- | A data URL from a media type and raw bytes, for 'decisionFiles'.
dataUrl :: Text -> ByteString -> Text
dataUrl mediaType bytes = "data:" <> mediaType <> ";base64," <> decodeUtf8 (B64.encode bytes)

-- | The answer to one question.
data Answer
  = -- | The answer to a choice question.
    ChoiceAnswer
      { answerChoice :: Text
      -- ^ The option chosen.
      , answerProbabilities :: Map Text Double
      -- ^ The probability of every option.
      , answerConfidence :: Double
      -- ^ The confidence of the choice.
      }
  | -- | The answer to a score question.
    ScoreAnswer
      { answerScore :: Double
      -- ^ The expected level, which may lie between two levels.
      , answerLegend :: Map Int Text
      -- ^ The description of each level, by level index.
      , answerLevelProbabilities :: Map Int Double
      -- ^ The probability of every level.
      , answerConfidence :: Double
      -- ^ The confidence of the score.
      }
  | -- | The answer to a yes or no question.
    NoulAnswer
      { answerNoul :: Double
      -- ^ The probability of true.
      }
  deriving stock (Eq, Show)

-- | A decision reply.
data DecisionReply = DecisionReply
  { decisionReplyModel :: Maybe Text
  -- ^ The model that answered, when the reply names it.
  , decisionAnswers :: Map Text Answer
  -- ^ One answer per question asked, by identifier.
  , decisionUsage :: Maybe Usage
  -- ^ @input_tokens@ as the prompt tokens and @output_tokens@ as the completion tokens.
  }
  deriving stock (Eq, Show)

-- | Read the body of a decision reply, given the request it answers. An answer is read by its
-- @type@, or, when it has none, by the type of the question asked under the same identifier. A
-- reply that is not an object, that lacks an asked question, or whose answer lacks a field of its
-- type gives a 'Left' that names what is missing.
parseDecisionReply :: DecisionRequest -> Value -> Either Text DecisionReply
parseDecisionReply request = \case
  Object top -> do
    answers <- case KM.lookup "answers" top of
      Just (Object found) -> pure found
      _ -> Left "the reply has no answers object"
    parsed <- traverse (readOne answers) (decisionQuestions request)
    pure
      DecisionReply
        { decisionReplyModel = case KM.lookup "model" top of
            Just (String name) -> Just name
            _ -> Nothing
        , decisionAnswers = Map.fromList parsed
        , decisionUsage = case KM.lookup "usage" top of
            Just (Object usage) ->
              Just
                Usage
                  { usagePromptTokens = intField usage "input_tokens"
                  , usageCompletionTokens = intField usage "output_tokens"
                  , usageTotalTokens = Nothing
                  }
            _ -> Nothing
        }
  _ -> Left "the reply is not a JSON object"
  where
    readOne answers (name, question) = case KM.lookup (K.fromText name) answers of
      Just (Object answer) ->
        let kind = case KM.lookup "type" answer of
              Just (String declared) -> declared
              _ -> criteriaType (questionCriteria question)
         in (,) name <$> readAnswer name kind answer
      _ -> Left ("the reply has no answer for the question " <> name)

criteriaType :: Criteria -> Text
criteriaType = \case
  ChoiceOf _ -> "choice"
  ScoreOf _ -> "score"
  Noul _ -> "noul"

readAnswer :: Text -> Text -> KM.KeyMap Value -> Either Text Answer
readAnswer name kind answer = case kind of
  "choice" ->
    ChoiceAnswer
      <$> required "choice" textOf
      <*> (Map.fromList <$> required "probabilities" (pairsOf numberValue))
      <*> required "confidence" numberOf
  "score" ->
    ScoreAnswer
      <$> required "score" numberOf
      <*> (Map.fromList <$> required "legend" (pairsOf (\case String t -> Just t; _ -> Nothing) >=> levels))
      <*> (Map.fromList <$> required "probabilities" (pairsOf numberValue >=> levels))
      <*> required "confidence" numberOf
  "noul" -> NoulAnswer <$> required "noul" numberOf
  other -> Left ("the answer to " <> name <> " has an unknown type " <> other)
  where
    required :: K.Key -> (Value -> Maybe a) -> Either Text a
    required field reader = case KM.lookup field answer >>= reader of
      Just found -> Right found
      Nothing -> Left ("the answer to " <> name <> " lacks " <> K.toText field)
    textOf = \case String t -> Just t; _ -> Nothing
    numberOf = numberValue
    pairsOf :: (Value -> Maybe b) -> Value -> Maybe [(Text, b)]
    pairsOf reader = \case
      Object o -> traverse (\(k, v) -> (,) (K.toText k) <$> reader v) (KM.toList o)
      _ -> Nothing
    levels :: [(Text, b)] -> Maybe [(Int, b)]
    levels = traverse (\(k, v) -> (,) <$> readMaybe (T.unpack k) <*> Just v)

numberValue :: Value -> Maybe Double
numberValue = \case
  Number n -> Just (toRealFloat n)
  _ -> Nothing

intField :: KM.KeyMap Value -> K.Key -> Maybe Int
intField object' key = case KM.lookup key object' of
  Just (Number n) -> toBoundedInteger n
  _ -> Nothing
