-- | Requests and replies of the llama.cpp decision endpoint @POST \/v1\/systemone@: one small model
-- answers several typed questions about a state in a single pass.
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
  ) where

import Data.Aeson (Value)
import Data.Aeson.Encoding (Encoding, encodingToLazyByteString)
import Data.Aeson.Encoding qualified as E
import Data.Aeson.Key qualified as K
import Data.ByteString (ByteString)
import Data.ByteString.Base64 qualified as B64
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8)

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
