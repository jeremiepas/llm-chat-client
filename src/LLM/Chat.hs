-- | A client-side model of OpenAI-compatible chat completion endpoints.
--
-- The module holds the pure part of the protocol: messages, tools, sampling
-- fields, request bodies, replies with the model name and token usage, and
-- the rejection categories an endpoint can produce. It can be used without a
-- network; the transport lives in "LLM.Chat.Client". The Realtime API, a
-- WebSocket session for voice and live text, is not part of this module: see
-- @LLM.Chat.Realtime@ and @LLM.Chat.Realtime.Event@.
--
-- @
-- let request =
--       ModelRequest
--         { requestModel = \"llama3.2\"
--         , requestMessages = [SystemMessage \"Say hello.\", UserMessage \"Hi!\"]
--         , requestTools = []
--         , requestSampling = mempty
--         , requestThinking = True
--         , requestMaxTokens = 128
--         , requestNoFallback = False
--         }
-- in requestBody request
-- @
module LLM.Chat
  ( module LLM.Chat.Tokens
  , module LLM.Chat.Embedding
    -- * Messages and tools
  , ToolDef (..)
  , OrderedJSON (..)
  , orderedSchema
  , ToolCall (..)
  , Message (..)
    -- * Sampling
  , Sampling
  , reservedFields
    -- * Requests
  , ModelRequest (..)
  , requestBody
  , requestBodyWith
  , streamingRequestBody
  , RequestOptions (..)
  , defaultRequestOptions
  , ToolChoice (..)
  , ResponseFormat (..)
  , estimateRequest
    -- * Replies
  , Reply (..)
  , parseReply
  , replyTruncated
  , replyLeft
    -- * Rejections
  , Rejection (..)
  , errorMessage
  , classifyRejection
  , scrubAddresses
  ) where

import Data.Aeson (Value (..), object, (.=))
import Data.Aeson.Encoding (Encoding, encodingToLazyByteString)
import Data.Aeson.Encoding qualified as E
import Data.Aeson.Key qualified as K
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isSpace)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TLE
import Data.Vector qualified as V
import LLM.Chat.Embedding
import LLM.Chat.Tokens

-- | A tool as a request declares it.
data ToolDef = ToolDef
  { toolDefName :: Text
  -- ^ The name the model uses to call the tool.
  , toolDefDescription :: Text
  -- ^ What the tool does, shown to the model.
  , toolDefParameters :: Value
  -- ^ JSON Schema of the arguments. A plain 'Value' is written with its
  -- keys in alphabetical order; to keep the order of the properties as you
  -- declare them, build it with 'orderedSchema'.
  }
  deriving stock (Eq, Show)

-- | JSON whose object keys keep the order they are listed in. An aeson
-- 'Value' cannot do that: its objects are key maps. Use it for the schema of
-- a tool or of a 'ResponseJsonSchema', through 'orderedSchema'.
data OrderedJSON
  = -- | An object, its keys in the order of the list.
    OrderedObject [(Text, OrderedJSON)]
  | -- | An array.
    OrderedArray [OrderedJSON]
  | -- | Any other JSON, written as aeson writes it (an object inside it is
    -- in alphabetical order).
    OrderedValue Value
  deriving stock (Eq, Show)

-- | A schema that is written with its keys in the order given. The result is
-- a 'Value' that 'requestBody' and 'requestBodyWith' recognise, so it goes
-- where a schema 'Value' goes, for example in 'toolDefParameters':
--
-- @
-- ToolDef \"finish\" \"End the turn.\" $ orderedSchema $
--   OrderedObject
--     [ (\"type\", OrderedValue \"object\")
--     , (\"properties\", OrderedObject
--         [ (\"summary\", OrderedValue (object [\"type\" .= \"string\"]))
--         , (\"confidence\", OrderedValue (object [\"type\" .= \"number\"]))
--         ])
--     ]
-- @
--
-- writes @summary@ before @confidence@. Outside this library the value is
-- an ordinary object with one reserved key, so do not send it anywhere else.
orderedSchema :: OrderedJSON -> Value
orderedSchema = Object . KM.singleton orderedMarker . treeValue
  where
    treeValue = \case
      OrderedObject pairs ->
        Object (KM.singleton "o" (Array (V.fromList [Array (V.fromList [String k, treeValue v]) | (k, v) <- pairs])))
      OrderedArray items -> Object (KM.singleton "a" (Array (V.fromList (map treeValue items))))
      OrderedValue v -> Object (KM.singleton "v" v)

orderedMarker :: K.Key
orderedMarker = "$llm-chat-client-ordered"

readOrdered :: Value -> Maybe OrderedJSON
readOrdered = \case
  Object o | [("o", Array pairs)] <- KM.toList o -> OrderedObject <$> traverse pair (V.toList pairs)
  Object o | [("a", Array items)] <- KM.toList o -> OrderedArray <$> traverse readOrdered (V.toList items)
  Object o | [("v", v)] <- KM.toList o -> Just (OrderedValue v)
  _ -> Nothing
  where
    pair = \case
      Array kv | [String k, v] <- V.toList kv -> (,) k <$> readOrdered v
      _ -> Nothing

-- A schema as it is written: in its declared order when it was built with
-- 'orderedSchema' (and it reads back), as aeson writes it otherwise.
schemaEncoding :: Value -> Encoding
schemaEncoding value = case value of
  Object o
    | [(key, tree)] <- KM.toList o
    , key == orderedMarker
    , Just ordered <- readOrdered tree ->
        orderedEncoding ordered
  _ -> E.value value
  where
    orderedEncoding = \case
      OrderedObject pairs -> E.pairs (foldMap (\(k, v) -> E.pair (K.fromText k) (orderedEncoding v)) pairs)
      OrderedArray items -> E.list orderedEncoding items
      OrderedValue v -> E.value v

-- | A tool call a model made: its identifier, the name of the tool, and the
-- arguments as the model wrote them (JSON text, not yet read).
data ToolCall = ToolCall
  { callId :: Text
  -- ^ The identifier used to answer this call.
  , callName :: Text
  -- ^ The name of the tool that was called.
  , callArguments :: Text
  -- ^ The arguments as JSON text.
  }
  deriving stock (Eq, Show)

-- | One message of a conversation.
data Message
  = SystemMessage Text
  -- ^ Instructions for the model.
  | UserMessage Text
  -- ^ Input from the user.
  | -- | What the model answered at an earlier turn: its text, its reasoning
    -- when it is passed back, and its calls.
    AssistantMessage Text (Maybe Text) [ToolCall]
  | -- | The result of a call, by the identifier of the call.
    ToolMessage Text Text
  deriving stock (Eq, Show)

-- | The sampling fields of a request, in the names the server reads. A
-- preset is written on every request, even when it equals the server's
-- defaults. Fields this module writes itself are listed in
-- 'reservedFields' and are ignored when they appear here. Any other field is
-- written as it is, @reasoning_effort@ included (for example @\"low\"@ or
-- @\"high\"@), as long as 'requestThinking' is true.
type Sampling = Map Text Value

-- | The request fields this module writes itself. A sampling preset cannot
-- name one of them.
reservedFields :: [Text]
reservedFields =
  [ "model"
  , "messages"
  , "tools"
  , "tool_choice"
  , "parallel_tool_calls"
  , "max_tokens"
  , "disable_fallbacks"
  , "response_format"
  , "stream"
  ]

-- | One chat completion request.
data ModelRequest = ModelRequest
  { requestModel :: Text
  -- ^ The model the endpoint should use.
  , requestMessages :: [Message]
  -- ^ The conversation so far.
  , requestTools :: [ToolDef]
  -- ^ The tools the model may call.
  , requestSampling :: Sampling
  -- ^ Sampling fields such as temperature or top_p.
  , requestThinking :: Bool
  -- ^ Whether thinking is left to the server. When false, requests ask for
  -- @reasoning_effort: none@, written exactly once and winning over any
  -- @reasoning_effort@ of 'requestSampling'. When true, a @reasoning_effort@
  -- of 'requestSampling' is written as it is.
  , requestMaxTokens :: Int
  -- ^ The limit on the answer, in tokens.
  , requestNoFallback :: Bool
  -- ^ Whether to ask a gateway not to substitute another model.
  }
  deriving stock (Eq, Show)

-- | How the model may pick a tool, the @tool_choice@ of a request.
data ToolChoice
  = -- | @\"auto\"@: the model decides whether to call a tool.
    ToolChoiceAuto
  | -- | @\"none\"@: the model does not call a tool.
    ToolChoiceNone
  | -- | @\"required\"@: the model must call a tool. This is the default.
    ToolChoiceRequired
  | -- | The model must call the tool of this name.
    ToolChoiceFunction Text
  deriving stock (Eq, Show)

-- | The shape of the answer, the @response_format@ of a request.
data ResponseFormat
  = -- | @{\"type\": \"json_object\"}@: the answer is some JSON object.
    ResponseJsonObject
  | -- | The answer is JSON that follows a schema.
    ResponseJsonSchema
      Text
      -- ^ The name of the schema.
      Bool
      -- ^ Whether the server must follow the schema strictly (@strict@).
      Value
      -- ^ The schema; build it with 'orderedSchema' to keep its key order.
  deriving stock (Eq, Show)

-- | What a request says beyond 'ModelRequest'. Start from
-- 'defaultRequestOptions' and change what you need:
--
-- @
-- defaultRequestOptions {optionsToolChoice = ToolChoiceAuto}
-- @
--
-- Fields may be added in a later version; write the record that way, not
-- with every field.
data RequestOptions = RequestOptions
  { optionsToolChoice :: ToolChoice
  -- ^ The @tool_choice@, written only when the request has tools.
  , optionsParallelToolCalls :: Bool
  -- ^ The @parallel_tool_calls@, written only when the request has tools.
  , optionsResponseFormat :: Maybe ResponseFormat
  -- ^ The @response_format@; nothing is written when it is 'Nothing'.
  }
  deriving stock (Eq, Show)

-- | The options 'requestBody' uses: a tool is required, tool calls are not
-- parallel, and the answer has no set format.
defaultRequestOptions :: RequestOptions
defaultRequestOptions =
  RequestOptions
    { optionsToolChoice = ToolChoiceRequired
    , optionsParallelToolCalls = False
    , optionsResponseFormat = Nothing
    }

-- | The body of the request, as JSON text. Equal to
-- @'requestBodyWith' 'defaultRequestOptions'@.
requestBody :: ModelRequest -> LBS.ByteString
requestBody = requestBodyWith defaultRequestOptions

-- | The body of the request with the given options, as JSON text.
--
-- @
-- requestBodyWith
--   defaultRequestOptions
--     { optionsToolChoice = ToolChoiceFunction \"finish\"
--     , optionsResponseFormat = Just ResponseJsonObject
--     }
--   request
-- @
requestBodyWith :: RequestOptions -> ModelRequest -> LBS.ByteString
requestBodyWith options = encodingToLazyByteString . requestEncoding False options

-- | The body of a streamed request: 'requestBodyWith' with @\"stream\": true@
-- and @\"stream_options\": {\"include_usage\": true}@, so that the final chunk
-- carries the token usage. A sampling field named @stream_options@ is
-- ignored. 'LLM.Chat.Client.streamChatCompletion' sends this body.
--
-- @
-- streamingRequestBody defaultRequestOptions request
-- @
streamingRequestBody :: RequestOptions -> ModelRequest -> LBS.ByteString
streamingRequestBody options = encodingToLazyByteString . requestEncoding True options

requestEncoding :: Bool -> RequestOptions -> ModelRequest -> Encoding
requestEncoding streaming options request =
  E.pairs
    ( E.pair "model" (E.text (requestModel request))
        <> E.pair "messages" (E.list messageEncoding (requestMessages request))
        <> E.pair "tools" (E.list toolEncoding (requestTools request))
        <> toolChoiceFields
        <> foldMap (E.pair "response_format" . responseFormatEncoding) (optionsResponseFormat options)
        <> E.pair "max_tokens" (E.int (requestMaxTokens request))
        <> foldMap
          (\(name, value) -> E.pair (K.fromText name) (E.value value))
          [ field
          | field@(name, _) <- Map.toAscList (requestSampling request)
          , name `notElem` reservedFields
          , not (streaming && name == "stream_options")
          , requestThinking request || name /= "reasoning_effort"
          ]
        <> (if requestThinking request then mempty else E.pair "reasoning_effort" (E.text "none"))
        <> (if requestNoFallback request then E.pair "disable_fallbacks" (E.bool True) else mempty)
        <> ( if streaming
              then E.pair "stream" (E.bool True) <> E.pair "stream_options" (E.pairs (E.pair "include_usage" (E.bool True)))
              else mempty
           )
    )
  where
    -- A request without tools omits these fields: some servers reject
    -- tool_choice when there is no tool to choose.
    toolChoiceFields
      | null (requestTools request) = mempty
      | otherwise =
          E.pair "tool_choice" (toolChoiceEncoding (optionsToolChoice options))
            <> E.pair "parallel_tool_calls" (E.bool (optionsParallelToolCalls options))

toolChoiceEncoding :: ToolChoice -> Encoding
toolChoiceEncoding = \case
  ToolChoiceAuto -> E.text "auto"
  ToolChoiceNone -> E.text "none"
  ToolChoiceRequired -> E.text "required"
  ToolChoiceFunction name ->
    E.pairs
      ( E.pair "type" (E.text "function")
          <> E.pair "function" (E.pairs (E.pair "name" (E.text name)))
      )

responseFormatEncoding :: ResponseFormat -> Encoding
responseFormatEncoding = \case
  ResponseJsonObject -> E.pairs (E.pair "type" (E.text "json_object"))
  ResponseJsonSchema name strict schema ->
    E.pairs
      ( E.pair "type" (E.text "json_schema")
          <> E.pair
            "json_schema"
            ( E.pairs
                ( E.pair "name" (E.text name)
                    <> E.pair "strict" (E.bool strict)
                    <> E.pair "schema" (schemaEncoding schema)
                )
            )
      )

toolEncoding :: ToolDef -> Encoding
toolEncoding tool =
  E.pairs
    ( E.pair "type" (E.text "function")
        <> E.pair
          "function"
          ( E.pairs
              ( E.pair "name" (E.text (toolDefName tool))
                  <> E.pair "description" (E.text (toolDefDescription tool))
                  <> E.pair "parameters" (schemaEncoding (toolDefParameters tool))
              )
          )
    )

messageEncoding :: Message -> Encoding
messageEncoding = \case
  SystemMessage text -> E.pairs (E.pair "role" (E.text "system") <> E.pair "content" (E.text text))
  UserMessage text -> E.pairs (E.pair "role" (E.text "user") <> E.pair "content" (E.text text))
  AssistantMessage text reasoning calls ->
    E.pairs
      ( E.pair "role" (E.text "assistant")
          <> E.pair "content" (E.text text)
          <> foldMap (E.pair "reasoning_content" . E.text) reasoning
          <> (if null calls then mempty else E.pair "tool_calls" (E.list callEncoding calls))
      )
  ToolMessage call text ->
    E.pairs
      ( E.pair "role" (E.text "tool")
          <> E.pair "tool_call_id" (E.text call)
          <> E.pair "content" (E.text text)
      )
  where
    callEncoding call =
      E.pairs
        ( E.pair "id" (E.text (callId call))
            <> E.pair "type" (E.text "function")
            <> E.pair
              "function"
              ( E.pairs
                  ( E.pair "name" (E.text (callName call))
                      <> E.pair "arguments" (E.text (callArguments call))
                  )
              )
        )

-- | The estimated size of a request: every text it carries (messages, the
-- reasoning passed back, calls and their arguments, and the names,
-- descriptions and parameter schemas of the tools), at the given ratio.
estimateRequest :: CharsPerToken -> ModelRequest -> Int
estimateRequest ratio request =
  sum
    ( map
        (estimateTokens ratio)
        (concatMap messageTexts (requestMessages request) <> map toolText (requestTools request))
    )
  where
    messageTexts = \case
      SystemMessage text -> [text]
      UserMessage text -> [text]
      AssistantMessage text reasoning calls ->
        text : maybe [] pure reasoning <> [callName call <> callArguments call | call <- calls]
      ToolMessage _ text -> [text]
    toolText tool =
      toolDefName tool
        <> toolDefDescription tool
        <> TL.toStrict (TLE.decodeUtf8 (encodingToLazyByteString (schemaEncoding (toolDefParameters tool))))

-- ---------------------------------------------------------------------------
-- Replies

-- | What a model answered at one turn.
data Reply = Reply
  { replyModel :: Maybe Text
  -- ^ The model that answered, as the response names it.
  , replyContent :: Text
  -- ^ The text of the answer.
  , replyReasoning :: Maybe Text
  -- ^ The reasoning the model returned, when it returned one.
  , replyCalls :: [ToolCall]
  -- ^ The tool calls of the answer.
  , replyFinishReason :: Maybe Text
  -- ^ Why the answer stopped, as the server names it.
  , replyUsage :: Maybe Usage
  -- ^ The token usage the server reported.
  }
  deriving stock (Eq, Show)

-- | Read a chat completion. Returns 'Left' when the value holds no answer.
parseReply :: Value -> Either Text Reply
parseReply = \case
  Object object' -> case KM.lookup "choices" object' of
    Just (Array choices) | Just (Object choice) <- choices V.!? 0 -> case KM.lookup "message" choice of
      Just (Object message) ->
        Right
          Reply
            { replyModel = text (KM.lookup "model" object')
            , replyContent = maybe "" id (text (KM.lookup "content" message))
            , replyReasoning = nonBlank (text (KM.lookup "reasoning_content" message))
            , replyCalls = case KM.lookup "tool_calls" message of
                Just (Array calls) -> [call index c | (index, Object c) <- zip [1 :: Int ..] (V.toList calls)]
                _ -> []
            , replyFinishReason = text (KM.lookup "finish_reason" choice)
            , replyUsage = usageOf object'
            }
      _ -> Left "the response holds no message"
    _ -> Left "the response holds no choice"
  _ -> Left "the response is not a JSON object"
  where
    text = \case
      Just (String s) -> Just s
      _ -> Nothing
    nonBlank = \case
      Just s | not (T.all isSpace s) -> Just s
      _ -> Nothing
    call index c =
      let function = case KM.lookup "function" c of
            Just (Object f) -> f
            _ -> KM.empty
       in ToolCall
            { callId = maybe ("call_" <> T.pack (show index)) id (nonBlank (text (KM.lookup "id" c)))
            , callName = maybe "" id (text (KM.lookup "name" function))
            , callArguments = case KM.lookup "arguments" function of
                Just (String s) -> s
                Just Null -> ""
                Nothing -> ""
                -- Some servers send the arguments already read: write them
                -- back as the JSON text a model would have produced.
                Just other -> TL.toStrict (TLE.decodeUtf8 (encodeValue other))
            }
    usageOf object' = case KM.lookup "usage" object' of
      Just (Object usage) ->
        Just
          Usage
            { usagePromptTokens = intField usage "prompt_tokens"
            , usageCompletionTokens = intField usage "completion_tokens"
            , usageTotalTokens = intField usage "total_tokens"
            }
      _ -> Nothing
    intField usage name = case KM.lookup name usage of
      Just (Number n) -> toBoundedInteger n
      _ -> Nothing
    encodeValue = encodingToLazyByteString . E.value

-- | Whether the output stopped at the output limit.
replyTruncated :: Reply -> Bool
replyTruncated reply = replyFinishReason reply == Just "length"

-- | What a turn left, for inspection: its text, its reasoning and its calls
-- as the model wrote them.
replyLeft :: Reply -> Value
replyLeft reply =
  object
    ( ["content" .= replyContent reply]
        <> ["reasoning_content" .= reasoning | Just reasoning <- [replyReasoning reply]]
        <> [ "tool_calls" .= [object ["name" .= callName c, "arguments" .= callArguments c] | c <- replyCalls reply]
           | not (null (replyCalls reply))
           ]
        <> ["finish_reason" .= reason | Just reason <- [replyFinishReason reply]]
    )

-- ---------------------------------------------------------------------------
-- Rejections

-- | What an answer that is not a completion means for a caller.
data Rejection
  = -- | The request does not fit the context of the model.
    RejectedForSize
  | -- | Nothing behind the endpoint answered: a gateway says its model
    -- server is down, or the request timed out.
    RejectedUnreachable
  | -- | The endpoint refused the key. What it said is not repeated: an
    -- endpoint may echo part of a key.
    RejectedCredentials
  | -- | Anything else, as the endpoint said it.
    RejectedOther
  deriving stock (Eq, Show)

-- | What the body of an error says: the message, with its type and code when
-- it gives them.
errorMessage :: Value -> Text
errorMessage = \case
  Object object' -> case KM.lookup "error" object' of
    Just (Object e) ->
      T.intercalate
        " · "
        ( [message | Just message <- [field e "message"]]
            <> [kind | Just kind <- [field e "type"]]
            <> [code | Just code <- [field e "code"]]
        )
    Just (String s) -> s
    _ -> maybe "" id (field object' "detail" <|> field object' "message")
  String s -> s
  _ -> ""
  where
    field e name = case KM.lookup name e of
      Just (String s) | not (T.null (T.strip s)) -> Just s
      Just (Number n) -> T.pack . show <$> (toBoundedInteger n :: Maybe Int)
      _ -> Nothing
    a <|> b = maybe b Just a

-- | Classify an HTTP status and an error message into a 'Rejection'. A
-- refused key wins over everything, then a size failure, then an
-- unreachable server. A size failure is a message about the context size, or
-- one that says the input is @too large to process@ for the batch size, as
-- llama.cpp does for a prompt or a decision larger than its batch.
classifyRejection :: Int -> Text -> Rejection
classifyRejection status message
  | status `elem` [401, 403] = RejectedCredentials
  | any (`T.isInfixOf` said) sizeWords = RejectedForSize
  | status `elem` [408, 502, 503, 504] || any (`T.isInfixOf` said) downWords = RejectedUnreachable
  | otherwise = RejectedOther
  where
    said = T.toLower message
    sizeWords =
      [ "exceed_context_size"
      , "context_length_exceeded"
      , "contextwindowexceeded"
      , "context window"
      , "context size"
      , "context length"
      , "maximum context"
      , "too large to process"
      ]
    downWords =
      [ "connection error"
      , "connection refused"
      , "apiconnectionerror"
      , "cannot connect"
      , "connect call failed"
      , "timed out"
      , "timeout"
      , "service unavailable"
      ]

-- | Remove every address from an error message. An endpoint may name the
-- server it stands in front of, and no address of a model server should reach
-- a log or a user.
scrubAddresses :: Text -> Text
scrubAddresses text = case T.breakOn "://" text of
  (before, rest)
    | T.null rest -> text
    | otherwise ->
        let scheme =
              T.takeWhileEnd
                (\c -> c `elem` ("abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ+" :: String))
                before
            kept = T.dropEnd (T.length scheme) before
            after = T.dropWhile (\c -> not (isSpace c) && c `notElem` ("\"'<>)]},;" :: String)) (T.drop 3 rest)
         in kept <> "<address>" <> scrubAddresses after
