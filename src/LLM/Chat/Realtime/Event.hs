-- |
-- Typed client and server events of the Realtime protocol, and their JSON.
--
-- These are the events of the @\/v1\/realtime@ WebSocket endpoint, which OpenAI serves, a LiteLLM
-- proxy in front of it, and llama.cpp from build b12129. vLLM does not serve it. llama.cpp takes
-- PCM16 at 16000 Hz in and gives PCM16 at 24000 Hz out (read the rates from @session.created@),
-- has no server turn detection, and accepts only session update, append, commit, clear, item create
-- (user text and function output), response create and cancel. The module is
-- pure: it has the eleven client events, the response configuration, a 'ToJSON' instance for the
-- server events so that a facade can re-emit them, the session configuration, and the server events, which
-- decode to a typed event or, for an unknown @type@, to 'ServerOther' holding the whole object.
-- The sessions that send and receive them are in "LLM.Chat.Realtime".
module LLM.Chat.Realtime.Event
  ( ClientEvent (..)
  , ConversationItem (..)
  , UserContent (..)
  , clientEventType
  , SessionConfig (..)
  , AudioFormat (..)
  , MaxOutputTokens (..)
  , ResponseConfig (..)
  , defaultResponseConfig
  , responseObject
  , TurnDetection (..)
  , InputTranscription (..)
  , FunctionTool (..)
  , ToolChoice (..)
  , defaultSessionConfig
  , sessionObject
  , ServerEvent (..)
  , ServerError (..)
  , decodeServerEvent
  ) where

import Data.Aeson
  ( FromJSON (..)
  , Object
  , ToJSON (..)
  , Value (..)
  , eitherDecode
  , object
  , withObject
  , (.:)
  , (.:?)
  , (.=)
  )
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types (Pair, Parser, parseEither, parseMaybe)
import Data.ByteString.Lazy (ByteString)
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T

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

-- | The configuration of a session, sent as the @session@ of @session.update@. A field left
-- 'Nothing' is not written.
data SessionConfig = SessionConfig
  { sessionInstructions :: Maybe Text
  -- ^ The system instructions.
  , sessionOutputModalities :: Maybe [Text]
  -- ^ The @output_modalities@: @"text"@ or @"audio"@.
  , sessionInputFormat :: Maybe AudioFormat
  -- ^ The format of the audio the client sends.
  , sessionOutputFormat :: Maybe AudioFormat
  -- ^ The format of the audio the server sends.
  , sessionVoice :: Maybe Text
  -- ^ The output voice.
  , sessionTurnDetection :: Maybe (Maybe TurnDetection)
  -- ^ 'Nothing' leaves it unset, @Just Nothing@ writes @null@ (no turn detection).
  , sessionInputTranscription :: Maybe InputTranscription
  -- ^ The transcription of the input audio.
  , sessionTools :: Maybe [FunctionTool]
  -- ^ The function tools.
  , sessionToolChoice :: Maybe ToolChoice
  -- ^ How the model picks a tool.
  , sessionMaxOutputTokens :: Maybe MaxOutputTokens
  -- ^ The limit on the tokens of one answer, written as @session.max_output_tokens@.
  , sessionExtra :: Object
  -- ^ A free object merged last at the top level of @session@; its keys win over the typed fields.
  }
  deriving stock (Eq, Show)

-- | A session configuration with every field unset.
defaultSessionConfig :: SessionConfig
defaultSessionConfig =
  SessionConfig
    { sessionInstructions = Nothing
    , sessionOutputModalities = Nothing
    , sessionInputFormat = Nothing
    , sessionOutputFormat = Nothing
    , sessionVoice = Nothing
    , sessionTurnDetection = Nothing
    , sessionInputTranscription = Nothing
    , sessionTools = Nothing
    , sessionToolChoice = Nothing
    , sessionMaxOutputTokens = Nothing
    , sessionExtra = KM.empty
    }

-- | An audio format of the session.
data AudioFormat
  = -- | @audio/pcm@ at 24000 Hz.
    AudioPcm
  | -- | @audio/pcm@ at the given rate in Hz.
    AudioPcmAt Int
  | -- | @audio/pcmu@ (G.711 μ-law).
    AudioPcmu
  | -- | @audio/pcma@ (G.711 A-law).
    AudioPcma
  deriving stock (Eq, Show)

-- | A limit on the tokens of an answer.
data MaxOutputTokens
  = -- | At most this many tokens.
    MaxOutputTokens Int
  | -- | No limit, written as @\"inf\"@.
    MaxOutputTokensInf
  deriving stock (Eq, Show)

instance ToJSON MaxOutputTokens where
  toJSON = \case
    MaxOutputTokens n -> toJSON n
    MaxOutputTokensInf -> String "inf"

-- | The overrides of one @response.create@, written as its @response@ object. A field left unset
-- is not written.
data ResponseConfig = ResponseConfig
  { responseOutputModalities :: Maybe [Text]
  -- ^ The @output_modalities@ of this response.
  , responseMaxOutputTokens :: Maybe MaxOutputTokens
  -- ^ The limit on the tokens of this response.
  , responseInstructions :: Maybe Text
  -- ^ The instructions of this response.
  , responseToolChoice :: Maybe ToolChoice
  -- ^ How the model picks a tool for this response.
  , responseExtra :: Object
  -- ^ A free object merged last; its keys win over the typed fields.
  }
  deriving stock (Eq, Show)

-- | A response configuration with every field unset.
defaultResponseConfig :: ResponseConfig
defaultResponseConfig = ResponseConfig Nothing Nothing Nothing Nothing KM.empty

-- | The @response@ object of a configuration, with 'responseExtra' merged last so its keys win.
responseObject :: ResponseConfig -> Object
responseObject c =
  KM.union (responseExtra c) $
    KM.fromList
      ( catMaybes
          [ opt "output_modalities" (responseOutputModalities c)
          , opt "max_output_tokens" (responseMaxOutputTokens c)
          , opt "instructions" (responseInstructions c)
          , opt "tool_choice" (responseToolChoice c)
          ]
      )

-- | The turn detection of the input audio.
data TurnDetection
  = -- | @server_vad@: the threshold, the prefix padding and the silence duration in ms.
    ServerVad (Maybe Double) (Maybe Int) (Maybe Int)
  | -- | @semantic_vad@: the eagerness (@low@, @medium@, @high@ or @auto@).
    SemanticVad (Maybe Text)
  deriving stock (Eq, Show)

-- | The transcription of the input audio: the model and the language.
data InputTranscription = InputTranscription
  { transcriptionModel :: Maybe Text
  -- ^ The transcription model.
  , transcriptionLanguage :: Maybe Text
  -- ^ The language of the input audio.
  }
  deriving stock (Eq, Show)

-- | A function tool the model may call.
data FunctionTool = FunctionTool
  { toolName :: Text
  -- ^ The function name.
  , toolDescription :: Maybe Text
  -- ^ What the function does.
  , toolParameters :: Maybe Value
  -- ^ The JSON schema of the parameters.
  }
  deriving stock (Eq, Show)

-- | How the model picks a tool.
data ToolChoice
  = -- | @auto@.
    ToolChoiceAuto
  | -- | @none@.
    ToolChoiceNone
  | -- | @required@.
    ToolChoiceRequired
  | -- | One function, by name.
    ToolChoiceFunction Text
  deriving stock (Eq, Show)

instance ToJSON AudioFormat where
  toJSON = \case
    AudioPcm -> object ["type" .= ("audio/pcm" :: Text), "rate" .= (24000 :: Int)]
    AudioPcmAt rate -> object ["type" .= ("audio/pcm" :: Text), "rate" .= rate]
    AudioPcmu -> object ["type" .= ("audio/pcmu" :: Text)]
    AudioPcma -> object ["type" .= ("audio/pcma" :: Text)]

instance ToJSON TurnDetection where
  toJSON = \case
    ServerVad th pad sil ->
      object
        ( ("type" .= ("server_vad" :: Text))
            : catMaybes [opt "threshold" th, opt "prefix_padding_ms" pad, opt "silence_duration_ms" sil]
        )
    SemanticVad e -> object (("type" .= ("semantic_vad" :: Text)) : catMaybes [opt "eagerness" e])

instance ToJSON InputTranscription where
  toJSON t =
    object (catMaybes [opt "model" (transcriptionModel t), opt "language" (transcriptionLanguage t)])

instance ToJSON FunctionTool where
  toJSON t =
    object
      ( [ "type" .= ("function" :: Text)
        , "name" .= toolName t
        ]
          <> catMaybes [opt "description" (toolDescription t), opt "parameters" (toolParameters t)]
      )

instance ToJSON ToolChoice where
  toJSON = \case
    ToolChoiceAuto -> String "auto"
    ToolChoiceNone -> String "none"
    ToolChoiceRequired -> String "required"
    ToolChoiceFunction n -> object ["type" .= ("function" :: Text), "name" .= n]

-- | A nested object, left out when it has no key.
nonEmpty :: Key.Key -> [Pair] -> Maybe Pair
nonEmpty _ [] = Nothing
nonEmpty k ps = Just (k .= object ps)

-- | The @session@ object of a configuration: @type@ is @"realtime"@, unset fields are left out and
-- 'sessionExtra' is merged last so its keys win.
sessionObject :: SessionConfig -> Object
sessionObject c = KM.union (sessionExtra c) typed
  where
    typed =
      KM.fromList
        ( ("type" .= ("realtime" :: Text))
            : catMaybes
              [ opt "instructions" (sessionInstructions c)
              , opt "output_modalities" (sessionOutputModalities c)
              , nonEmpty "audio" (catMaybes [nonEmpty "input" input, nonEmpty "output" output])
              , opt "tools" (sessionTools c)
              , opt "tool_choice" (sessionToolChoice c)
              , opt "max_output_tokens" (sessionMaxOutputTokens c)
              ]
        )
    input =
      catMaybes
        [ opt "format" (sessionInputFormat c)
        , opt "transcription" (sessionInputTranscription c)
        , opt "turn_detection" (sessionTurnDetection c)
        ]
    output = catMaybes [opt "format" (sessionOutputFormat c), opt "voice" (sessionVoice c)]

instance ToJSON SessionConfig where
  toJSON = Object . sessionObject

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

-- | The error of a server @error@ event.
data ServerError = ServerError
  { errorType :: Text
  -- ^ The error @type@.
  , errorCode :: Maybe Text
  -- ^ The error @code@.
  , errorMessage :: Text
  -- ^ The human-readable @message@.
  , errorParam :: Maybe Text
  -- ^ The @param@ the error is about.
  , errorEventId :: Maybe Text
  -- ^ The @event_id@ of the client event that caused it.
  }
  deriving stock (Eq, Show)

-- | An event the server sends. Every typed constructor takes the server @event_id@ first. The
-- other fields follow the order of the matching event file of the reference.
data ServerEvent
  = -- | @session.created@: the event id and the @session@ object.
    SessionCreated Text Object
  | -- | @session.updated@: the event id and the @session@ object.
    SessionUpdated Text Object
  | -- | @error@: the event id and the error.
    ServerErrorEvent Text ServerError
  | -- | @input_audio_buffer.speech_started@: the event id, @audio_start_ms@ and @item_id@.
    SpeechStarted Text Int Text
  | -- | @input_audio_buffer.speech_stopped@: the event id, @audio_end_ms@ and @item_id@.
    SpeechStopped Text Int Text
  | -- | @input_audio_buffer.committed@: the event id, @item_id@ and the optional @previous_item_id@.
    AudioBufferCommitted Text Text (Maybe Text)
  | -- | @input_audio_buffer.cleared@.
    AudioBufferCleared Text
  | -- | @conversation.item.input_audio_transcription.delta@: the event id, @item_id@, the optional
    -- @content_index@ and the optional @delta@ (a frame can carry only @logprobs@).
    TranscriptionDelta Text Text (Maybe Int) (Maybe Text)
  | -- | @conversation.item.input_audio_transcription.completed@: the event id, @item_id@,
    -- @content_index@ and the @transcript@.
    TranscriptionCompleted Text Text Int Text
  | -- | @response.created@: the event id and the @response@ object.
    ResponseCreated Text Object
  | -- | @response.done@: the event id and the @response@ object.
    ResponseDone Text Object
  | -- | @response.output_audio.delta@: the event id, @response_id@, @item_id@, @output_index@,
    -- @content_index@ and the base64 @delta@.
    OutputAudioDelta Text Text Text Int Int Text
  | -- | @response.output_audio.done@: the event id, @response_id@, @item_id@, @output_index@ and
    -- @content_index@.
    OutputAudioDone Text Text Text Int Int
  | -- | @response.output_audio_transcript.delta@: like 'OutputAudioDelta', with a text @delta@.
    OutputAudioTranscriptDelta Text Text Text Int Int Text
  | -- | @response.output_audio_transcript.done@: like 'OutputAudioDelta', with the @transcript@.
    OutputAudioTranscriptDone Text Text Text Int Int Text
  | -- | @response.output_text.delta@: like 'OutputAudioDelta', with a text @delta@.
    OutputTextDelta Text Text Text Int Int Text
  | -- | @response.output_text.done@: like 'OutputAudioDelta', with the @text@.
    OutputTextDone Text Text Text Int Int Text
  | -- | @response.function_call_arguments.delta@: the event id, @response_id@, @item_id@,
    -- @output_index@, @call_id@ and the @delta@.
    FunctionCallArgumentsDelta Text Text Text Int Text Text
  | -- | @response.function_call_arguments.done@: the event id, @response_id@, @item_id@,
    -- @output_index@, @call_id@, the function @name@ and the @arguments@ text.
    FunctionCallArgumentsDone Text Text Text Int Text Text Text
  | -- | @rate_limits.updated@: the event id and the @rate_limits@ objects.
    RateLimitsUpdated Text [Object]
  | -- | Any other event: its @type@ and the whole JSON object.
    ServerOther Text Object
  deriving stock (Eq, Show)

-- | Encode an event as the server writes it, so that 'decodeServerEvent' reads back the same event.
-- Fields the decoder drops are not written; 'ServerOther' encodes to the object it holds.
instance ToJSON ServerEvent where
  toJSON = \case
    SessionCreated e session -> typed "session.created" e ["session" .= session]
    SessionUpdated e session -> typed "session.updated" e ["session" .= session]
    ServerErrorEvent e err ->
      typed
        "error"
        e
        [ "error"
            .= object
              ( [ "type" .= errorType err
                , "message" .= errorMessage err
                ]
                  <> catMaybes
                    [ opt "code" (errorCode err)
                    , opt "param" (errorParam err)
                    , opt "event_id" (errorEventId err)
                    ]
              )
        ]
    SpeechStarted e ms item -> typed "input_audio_buffer.speech_started" e ["audio_start_ms" .= ms, "item_id" .= item]
    SpeechStopped e ms item -> typed "input_audio_buffer.speech_stopped" e ["audio_end_ms" .= ms, "item_id" .= item]
    AudioBufferCommitted e item previous ->
      typed "input_audio_buffer.committed" e (("item_id" .= item) : catMaybes [opt "previous_item_id" previous])
    AudioBufferCleared e -> typed "input_audio_buffer.cleared" e []
    TranscriptionDelta e item index delta ->
      typed
        "conversation.item.input_audio_transcription.delta"
        e
        (("item_id" .= item) : catMaybes [opt "content_index" index, opt "delta" delta])
    TranscriptionCompleted e item index transcript ->
      typed
        "conversation.item.input_audio_transcription.completed"
        e
        ["item_id" .= item, "content_index" .= index, "transcript" .= transcript]
    ResponseCreated e response -> typed "response.created" e ["response" .= response]
    ResponseDone e response -> typed "response.done" e ["response" .= response]
    OutputAudioDelta e r i o c d -> content "response.output_audio.delta" "delta" e r i o c d
    OutputAudioDone e r i o c ->
      typed "response.output_audio.done" e ["response_id" .= r, "item_id" .= i, "output_index" .= o, "content_index" .= c]
    OutputAudioTranscriptDelta e r i o c d -> content "response.output_audio_transcript.delta" "delta" e r i o c d
    OutputAudioTranscriptDone e r i o c d -> content "response.output_audio_transcript.done" "transcript" e r i o c d
    OutputTextDelta e r i o c d -> content "response.output_text.delta" "delta" e r i o c d
    OutputTextDone e r i o c d -> content "response.output_text.done" "text" e r i o c d
    FunctionCallArgumentsDelta e r i o call d ->
      typed
        "response.function_call_arguments.delta"
        e
        ["response_id" .= r, "item_id" .= i, "output_index" .= o, "call_id" .= call, "delta" .= d]
    FunctionCallArgumentsDone e r i o call name arguments ->
      typed
        "response.function_call_arguments.done"
        e
        ["response_id" .= r, "item_id" .= i, "output_index" .= o, "call_id" .= call, "name" .= name, "arguments" .= arguments]
    RateLimitsUpdated e limits -> typed "rate_limits.updated" e ["rate_limits" .= limits]
    ServerOther _ o -> Object o
    where
      typed :: Text -> Text -> [Pair] -> Value
      typed ty e rest = object (("type" .= ty) : ("event_id" .= e) : rest)
      content ty field e r i o c d =
        typed ty e ["response_id" .= (r :: Text), "item_id" .= (i :: Text), "output_index" .= (o :: Int), "content_index" .= (c :: Int), Key.fromText field .= (d :: Text)]

-- | Decode a server frame. A frame of an unknown @type@ gives 'ServerOther'; a frame of a known
-- @type@ whose fields do not match gives a 'Left' naming the type.
decodeServerEvent :: ByteString -> Either Text ServerEvent
decodeServerEvent bytes = do
  o <- either (Left . T.pack) Right (eitherDecode bytes)
  ty <- either (Left . T.pack) Right (parseEither (.: "type") o)
  case parseEither (serverEvent ty) o of
    Left e -> Left ("bad " <> ty <> " event: " <> T.pack e)
    Right ev -> Right ev

serverEvent :: Text -> Object -> Parser ServerEvent
serverEvent ty o = case ty of
  "session.created" -> SessionCreated <$> eid <*> o .: "session"
  "session.updated" -> SessionUpdated <$> eid <*> o .: "session"
  "error" -> do
    e <- o .: "error"
    err <-
      ServerError
        <$> e .: "type"
        <*> e .:? "code"
        <*> e .: "message"
        <*> e .:? "param"
        <*> e .:? "event_id"
    ServerErrorEvent <$> eid <*> pure err
  "input_audio_buffer.speech_started" ->
    SpeechStarted <$> eid <*> o .: "audio_start_ms" <*> o .: "item_id"
  "input_audio_buffer.speech_stopped" ->
    SpeechStopped <$> eid <*> o .: "audio_end_ms" <*> o .: "item_id"
  "input_audio_buffer.committed" ->
    AudioBufferCommitted <$> eid <*> o .: "item_id" <*> o .:? "previous_item_id"
  "input_audio_buffer.cleared" -> AudioBufferCleared <$> eid
  "conversation.item.input_audio_transcription.delta" ->
    TranscriptionDelta <$> eid <*> o .: "item_id" <*> o .:? "content_index" <*> o .:? "delta"
  "conversation.item.input_audio_transcription.completed" ->
    TranscriptionCompleted <$> eid <*> o .: "item_id" <*> o .: "content_index" <*> o .: "transcript"
  "response.created" -> ResponseCreated <$> eid <*> o .: "response"
  "response.done" -> ResponseDone <$> eid <*> o .: "response"
  "response.output_audio.delta" -> content OutputAudioDelta "delta"
  "response.output_audio.done" -> OutputAudioDone <$> eid <*> o .: "response_id" <*> o .: "item_id" <*> o .: "output_index" <*> o .: "content_index"
  "response.output_audio_transcript.delta" -> content OutputAudioTranscriptDelta "delta"
  "response.output_audio_transcript.done" -> content OutputAudioTranscriptDone "transcript"
  "response.output_text.delta" -> content OutputTextDelta "delta"
  "response.output_text.done" -> content OutputTextDone "text"
  "response.function_call_arguments.delta" ->
    FunctionCallArgumentsDelta <$> eid <*> o .: "response_id" <*> o .: "item_id" <*> o .: "output_index" <*> o .: "call_id" <*> o .: "delta"
  "response.function_call_arguments.done" ->
    FunctionCallArgumentsDone
      <$> eid
      <*> o .: "response_id"
      <*> o .: "item_id"
      <*> o .: "output_index"
      <*> o .: "call_id"
      <*> o .: "name"
      <*> o .: "arguments"
  "rate_limits.updated" -> RateLimitsUpdated <$> eid <*> o .: "rate_limits"
  _ -> pure (ServerOther ty o)
  where
    eid :: Parser Text
    eid = o .: "event_id"
    content mk field =
      mk <$> eid <*> o .: "response_id" <*> o .: "item_id" <*> o .: "output_index" <*> o .: "content_index" <*> o .: field
