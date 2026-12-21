-- | Typed client and server events of the Realtime protocol, and their JSON.
module LLM.Chat.Realtime.Event
  ( ClientEvent (..)
  , ConversationItem (..)
  , UserContent (..)
  , clientEventType
  ) where

import Data.Aeson
  ( FromJSON (..)
  , Object
  , ToJSON (..)
  , Value (..)
  , object
  , withObject
  , (.:)
  , (.:?)
  , (.=)
  )
import Data.Aeson.Key qualified as Key
import Data.Aeson.Types (Pair, Parser, parseMaybe)
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)

-- | An event the client sends. Every constructor takes the optional client @event_id@ first.
data ClientEvent
  = -- | @session.update@: the event id and the @session@ object.
    SessionUpdate (Maybe Text) Object
  | -- | @input_audio_buffer.append@: the event id and the base64 @audio@.
    InputAudioBufferAppend (Maybe Text) Text
  | -- | @input_audio_buffer.commit@.
    InputAudioBufferCommit (Maybe Text)
  | -- | @input_audio_buffer.clear@.
    InputAudioBufferClear (Maybe Text)
  | -- | @output_audio_buffer.clear@.
    OutputAudioBufferClear (Maybe Text)
  | -- | @conversation.item.create@: the event id, the optional @previous_item_id@ and the item.
    ConversationItemCreate (Maybe Text) (Maybe Text) ConversationItem
  | -- | @conversation.item.retrieve@: the event id and the @item_id@.
    ConversationItemRetrieve (Maybe Text) Text
  | -- | @conversation.item.truncate@: the event id, the @item_id@, the @content_index@ and the
    -- @audio_end_ms@.
    ConversationItemTruncate (Maybe Text) Text Int Int
  | -- | @conversation.item.delete@: the event id and the @item_id@.
    ConversationItemDelete (Maybe Text) Text
  | -- | @response.create@: the event id and the optional @response@ object.
    ResponseCreate (Maybe Text) (Maybe Object)
  | -- | @response.cancel@: the event id and the optional @response_id@.
    ResponseCancel (Maybe Text) (Maybe Text)
  deriving stock (Eq, Show)

-- | An item of @conversation.item.create@.
data ConversationItem
  = -- | A user message.
    UserMessage [UserContent]
  | -- | An assistant message holding @output_text@ parts.
    AssistantMessage [Text]
  | -- | A system message holding @input_text@ parts.
    SystemMessage [Text]
  | -- | A @function_call_output@: the @call_id@ and the @output@.
    FunctionCallOutput Text Text
  | -- | Any other item, kept as the JSON object it is.
    OtherItem Object
  deriving stock (Eq, Show)

-- | A part of a user message.
data UserContent
  = -- | An @input_text@ part.
    InputText Text
  | -- | An @input_audio@ part: the base64 audio and the optional transcript.
    InputAudio Text (Maybe Text)
  deriving stock (Eq, Show)

-- | The @type@ string of a client event.
clientEventType :: ClientEvent -> Text
clientEventType = \case
  SessionUpdate {} -> "session.update"
  InputAudioBufferAppend {} -> "input_audio_buffer.append"
  InputAudioBufferCommit {} -> "input_audio_buffer.commit"
  InputAudioBufferClear {} -> "input_audio_buffer.clear"
  OutputAudioBufferClear {} -> "output_audio_buffer.clear"
  ConversationItemCreate {} -> "conversation.item.create"
  ConversationItemRetrieve {} -> "conversation.item.retrieve"
  ConversationItemTruncate {} -> "conversation.item.truncate"
  ConversationItemDelete {} -> "conversation.item.delete"
  ResponseCreate {} -> "response.create"
  ResponseCancel {} -> "response.cancel"

opt :: ToJSON a => Key.Key -> Maybe a -> Maybe Pair
opt k = fmap (\v -> k .= v)

-- | The @type@ field with the optional @event_id@ and the other fields.
envelope :: ClientEvent -> Maybe Text -> [Pair] -> Value
envelope ev eid rest =
  object (("type" .= clientEventType ev) : catMaybes [opt "event_id" eid] <> rest)

instance ToJSON ClientEvent where
  toJSON ev = case ev of
    SessionUpdate eid s -> envelope ev eid ["session" .= s]
    InputAudioBufferAppend eid a -> envelope ev eid ["audio" .= a]
    InputAudioBufferCommit eid -> envelope ev eid []
    InputAudioBufferClear eid -> envelope ev eid []
    OutputAudioBufferClear eid -> envelope ev eid []
    ConversationItemCreate eid prev item ->
      envelope ev eid (catMaybes [opt "previous_item_id" prev] <> ["item" .= item])
    ConversationItemRetrieve eid i -> envelope ev eid ["item_id" .= i]
    ConversationItemTruncate eid i c e ->
      envelope ev eid ["item_id" .= i, "content_index" .= c, "audio_end_ms" .= e]
    ConversationItemDelete eid i -> envelope ev eid ["item_id" .= i]
    ResponseCreate eid r -> envelope ev eid (catMaybes [opt "response" r])
    ResponseCancel eid r -> envelope ev eid (catMaybes [opt "response_id" r])

instance FromJSON ClientEvent where
  parseJSON = withObject "ClientEvent" $ \o -> do
    ty <- o .: "type"
    eid <- o .:? "event_id"
    case (ty :: Text) of
      "session.update" -> SessionUpdate eid <$> o .: "session"
      "input_audio_buffer.append" -> InputAudioBufferAppend eid <$> o .: "audio"
      "input_audio_buffer.commit" -> pure (InputAudioBufferCommit eid)
      "input_audio_buffer.clear" -> pure (InputAudioBufferClear eid)
      "output_audio_buffer.clear" -> pure (OutputAudioBufferClear eid)
      "conversation.item.create" ->
        ConversationItemCreate eid <$> o .:? "previous_item_id" <*> o .: "item"
      "conversation.item.retrieve" -> ConversationItemRetrieve eid <$> o .: "item_id"
      "conversation.item.truncate" ->
        ConversationItemTruncate eid <$> o .: "item_id" <*> o .: "content_index" <*> o .: "audio_end_ms"
      "conversation.item.delete" -> ConversationItemDelete eid <$> o .: "item_id"
      "response.create" -> ResponseCreate eid <$> o .:? "response"
      "response.cancel" -> ResponseCancel eid <$> o .:? "response_id"
      other -> fail ("unknown client event type: " <> show other)

instance ToJSON UserContent where
  toJSON = \case
    InputText t -> object ["type" .= ("input_text" :: Text), "text" .= t]
    InputAudio a tr ->
      object (["type" .= ("input_audio" :: Text), "audio" .= a] <> catMaybes [opt "transcript" tr])

instance FromJSON UserContent where
  parseJSON = withObject "UserContent" $ \o -> do
    ty <- o .: "type"
    case (ty :: Text) of
      "input_text" -> InputText <$> o .: "text"
      "input_audio" -> InputAudio <$> o .: "audio" <*> o .:? "transcript"
      other -> fail ("unknown user content type: " <> show other)

textPart :: Text -> Text -> Value
textPart ty t = object ["type" .= ty, "text" .= t]

message :: Text -> [Value] -> Value
message role content = object ["type" .= ("message" :: Text), "role" .= role, "content" .= content]

instance ToJSON ConversationItem where
  toJSON = \case
    UserMessage cs -> message "user" (map toJSON cs)
    AssistantMessage ts -> message "assistant" (map (textPart "output_text") ts)
    SystemMessage ts -> message "system" (map (textPart "input_text") ts)
    FunctionCallOutput c o ->
      object ["type" .= ("function_call_output" :: Text), "call_id" .= c, "output" .= o]
    OtherItem o -> Object o

instance FromJSON ConversationItem where
  parseJSON = withObject "ConversationItem" $ \o ->
    pure (fromMaybe (OtherItem o) (parseMaybe typed o))
    where
      typed :: Object -> Parser ConversationItem
      typed o = do
        ty <- o .: "type"
        case (ty :: Text) of
          "function_call_output" -> FunctionCallOutput <$> o .: "call_id" <*> o .: "output"
          "message" -> do
            role <- o .: "role"
            case (role :: Text) of
              "user" -> UserMessage <$> o .: "content"
              "assistant" -> AssistantMessage <$> (o .: "content" >>= mapM (texts "output_text"))
              "system" -> SystemMessage <$> (o .: "content" >>= mapM (texts "input_text"))
              _ -> fail "other role"
          _ -> fail "other item"
      texts :: Text -> Object -> Parser Text
      texts want p = do
        ty <- p .: "type"
        if (ty :: Text) == want then p .: "text" else fail "other part"
