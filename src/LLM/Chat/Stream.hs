-- | The pure part of streaming chat completions: the Server-Sent-Events
-- framing of the body, the chunks it carries, and the folding of those
-- chunks into the 'Reply' a non-streamed call would have returned. Nothing
-- here touches a network; "LLM.Chat.Client" holds 'LLM.Chat.Client.streamChatCompletion',
-- which feeds these functions with the bytes it reads.
--
-- @
-- streamReply
--   [ \"data: {\\\"choices\\\":[{\\\"delta\\\":{\\\"content\\\":\\\"Hel\\\"}}]}\\n\\n\"
--   , \"data: {\\\"choices\\\":[{\\\"delta\\\":{\\\"content\\\":\\\"lo\\\"},\\\"finish_reason\\\":\\\"stop\\\"}]}\\n\\ndata: [DONE]\\n\\n\"
--   ]
-- -- Right (Reply {replyContent = \"Hello\", replyFinishReason = Just \"stop\", ...})
-- @
module LLM.Chat.Stream
  ( -- * Server-Sent Events
    SseState
  , emptySse
  , feedSse
  , finishSse
    -- * Chunks and deltas
  , Delta (..)
  , ToolCallFragment (..)
  , Frame (..)
  , readFrame
    -- * Assembling a reply
  , Assembly
  , emptyAssembly
  , applyDelta
  , applyFrame
  , assemblyReply
  , assemblyFinished
  , StreamFailure (..)
  , finishAssembly
  , streamReply
    -- * What a caller decides
  , StreamControl (..)
  , Streamed (..)
  ) where

import Data.Aeson (Value (..), eitherDecodeStrict)
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Char (isSpace)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8With, encodeUtf8)
import Data.Text.Encoding.Error (lenientDecode)
import Data.Vector qualified as V
import LLM.Chat (Reply (..), ToolCall (..))
import LLM.Chat.Tokens (Usage (..))

-- ---------------------------------------------------------------------------
-- Server-Sent Events

-- | Where the framing of a body stands: the bytes of a line not yet ended and
-- the @data@ lines of the event being read.
data SseState = SseState
  { sseBuffer :: ByteString
  , sseData :: [Text]
  , sseHasData :: Bool
  }
  deriving stock (Eq, Show)

-- | The state before any byte.
emptySse :: SseState
emptySse = SseState BS.empty [] False

-- | Add bytes to the framing and return the events they complete, each as
-- the text of its @data@ field (several @data@ lines are joined with a
-- newline). The bytes may end anywhere, inside a line, a character or a
-- @CR LF@ pair; lines end with LF, CR LF or CR; comment lines (starting with
-- a colon) and fields other than @data@ are dropped, and so are keep-alives.
--
-- @
-- let (events, state) = feedSse \"data: a\\ndata: b\\n\\ndata: c\" emptySse
-- -- events == [\"a\\nb\"]; finishSse state == [\"c\"]
-- @
feedSse :: ByteString -> SseState -> ([Text], SseState)
feedSse chunk state = go [] state {sseBuffer = sseBuffer state <> chunk}
  where
    go acc st = case nextLine (sseBuffer st) of
      Nothing -> (reverse acc, st)
      Just (line, rest) ->
        let (out, st') = sseLine line st {sseBuffer = rest}
         in go (maybe acc (: acc) out) st'

-- | The events the end of the body completes: the last line is ended and the
-- event being read is dispatched, so a server that closes right after its
-- last @data@ line, without a blank line, loses nothing.
finishSse :: SseState -> [Text]
finishSse state =
  let buffer = sseBuffer state
      (events, st) = feedSse BS.empty state {sseBuffer = if BS.null buffer then buffer else buffer <> "\n"}
      lastOnes = [dispatch st | sseHasData st]
   in events <> lastOnes
  where
    dispatch st = T.intercalate "\n" (reverse (sseData st))

-- A complete line and what follows it. A CR at the very end waits for the
-- next byte, which may be the LF of a CR LF pair.
nextLine :: ByteString -> Maybe (ByteString, ByteString)
nextLine bytes = case BS.findIndex (\b -> b == 10 || b == 13) bytes of
  Nothing -> Nothing
  Just i ->
    let line = BS.take i bytes
        after = BS.drop (i + 1) bytes
     in if BS.index bytes i == 13
          then
            if BS.null after
              then Nothing
              else Just (line, if BS.head after == 10 then BS.drop 1 after else after)
          else Just (line, after)

sseLine :: ByteString -> SseState -> (Maybe Text, SseState)
sseLine line st
  | BS.null line =
      if sseHasData st
        then (Just (T.intercalate "\n" (reverse (sseData st))), st {sseData = [], sseHasData = False})
        else (Nothing, st)
  | BS.head line == 58 = (Nothing, st)
  | otherwise =
      let (name, rest) = BS.break (== 58) line
          value0 = BS.drop 1 rest
          value = if not (BS.null value0) && BS.head value0 == 32 then BS.drop 1 value0 else value0
       in if name == "data"
            then (Nothing, st {sseData = decodeUtf8With lenientDecode value : sseData st, sseHasData = True})
            else (Nothing, st)

-- ---------------------------------------------------------------------------
-- Chunks and deltas

-- | A piece of a tool call, as a chunk carries it. Pieces of one call share
-- an index; the first has the identifier and the name, the others the next
-- fragments of the arguments.
data ToolCallFragment = ToolCallFragment
  { fragmentIndex :: Int
  -- ^ The position of the call in the answer.
  , fragmentId :: Maybe Text
  -- ^ The identifier of the call, in its first piece.
  , fragmentName :: Maybe Text
  -- ^ The name of the tool, in its first piece.
  , fragmentArguments :: Maybe Text
  -- ^ The next piece of the arguments, as JSON text.
  }
  deriving stock (Eq, Show)

-- | One thing a chunk says. A caller's callback receives these.
data Delta
  = -- | The model that answers, as the chunk names it.
    ModelNamed Text
  | -- | Text of the answer.
    ContentDelta Text
  | -- | Text of the reasoning (the @reasoning_content@ field, as
    -- 'LLM.Chat.parseReply' reads it).
    ReasoningDelta Text
  | -- | A piece of a tool call.
    ToolCallDelta ToolCallFragment
  | -- | Why the answer stopped.
    FinishDelta Text
  | -- | The token usage, in the last chunk.
    UsageDelta Usage
  deriving stock (Eq, Show)

-- | What the data of one event is.
data Frame
  = -- | The chunk carries these deltas (maybe none).
    FrameDeltas [Delta]
  | -- | @[DONE]@: the end of the stream.
    FrameDone
  | -- | The server sent an error object, with its message.
    FrameError Text
  | -- | The data is not JSON, or not an object.
    FrameInvalid
  deriving stock (Eq, Show)

-- | Read the data of one event.
--
-- >>> readFrame "[DONE]"
-- FrameDone
readFrame :: Text -> Frame
readFrame raw
  | T.strip raw == "[DONE]" = FrameDone
  | otherwise = case eitherDecodeStrict (encodeUtf8 raw) of
      Right (Object o)
        | Just err <- KM.lookup "error" o -> FrameError (errorText err)
        | otherwise -> FrameDeltas (chunkDeltas o)
      _ -> FrameInvalid
  where
    errorText = \case
      Object e | Just (String m) <- KM.lookup "message" e -> m
      String s -> s
      _ -> ""

chunkDeltas :: KM.KeyMap Value -> [Delta]
chunkDeltas o =
  [ModelNamed m | Just (String m) <- [KM.lookup "model" o]]
    <> concat [fromChoice c | Just (Array cs) <- [KM.lookup "choices" o], Just (Object c) <- [cs V.!? 0]]
    <> [UsageDelta u | Just (Object usage) <- [KM.lookup "usage" o], let u = usageOf usage]
  where
    fromChoice c =
      concat
        [ [ContentDelta t | Just (String t) <- [KM.lookup "content" d], not (T.null t)]
        , [ReasoningDelta t | Just (String t) <- [KM.lookup "reasoning_content" d], not (T.null t)]
        , [ ToolCallDelta (fragment k)
          | Just (Array calls) <- [KM.lookup "tool_calls" d]
          , (k, Object call) <- zip [0 :: Int ..] (V.toList calls)
          , let fragment pos = fragmentOf pos call
          ]
        , [FinishDelta r | Just (String r) <- [KM.lookup "finish_reason" c]]
        ]
      where
        d = case KM.lookup "delta" c of
          Just (Object x) -> x
          _ -> KM.empty
    fragmentOf pos call =
      let function = case KM.lookup "function" call of
            Just (Object f) -> f
            _ -> KM.empty
          str key m = case KM.lookup key m of
            Just (String s) -> Just s
            _ -> Nothing
       in ToolCallFragment
            { fragmentIndex = case KM.lookup "index" call of
                Just (Number n) | Just i <- toBoundedInteger n -> i
                _ -> pos
            , fragmentId = str "id" call
            , fragmentName = str "name" function
            , fragmentArguments = str "arguments" function
            }
    usageOf usage =
      Usage
        { usagePromptTokens = intField usage "prompt_tokens"
        , usageCompletionTokens = intField usage "completion_tokens"
        , usageTotalTokens = intField usage "total_tokens"
        }
    intField usage name = case KM.lookup name usage of
      Just (Number n) -> toBoundedInteger n
      _ -> Nothing

-- ---------------------------------------------------------------------------
-- Assembling a reply

data PartialCall = PartialCall (Maybe Text) Text Text

-- | The answer being assembled from the deltas read so far.
data Assembly = Assembly
  { asModel :: Maybe Text
  , asContent :: [Text]
  , asReasoning :: [Text]
  , asCalls :: Map Int PartialCall
  , asFinish :: Maybe Text
  , asUsage :: Maybe Usage
  , asDone :: Bool
  , asFailure :: Maybe StreamFailure
  }

-- | Nothing read yet.
emptyAssembly :: Assembly
emptyAssembly = Assembly Nothing [] [] Map.empty Nothing Nothing False Nothing

-- | Add one delta. Tool calls are assembled by index: identifier and name
-- from the first piece that has them, the pieces of the arguments appended in
-- the order they come. A later finish reason or usage replaces an earlier one.
applyDelta :: Delta -> Assembly -> Assembly
applyDelta delta a = case delta of
  ModelNamed m -> a {asModel = Just m}
  ContentDelta t -> a {asContent = t : asContent a}
  ReasoningDelta t -> a {asReasoning = t : asReasoning a}
  FinishDelta r -> a {asFinish = Just r}
  UsageDelta u -> a {asUsage = Just u}
  ToolCallDelta f ->
    a {asCalls = Map.alter (Just . merge f) (fragmentIndex f) (asCalls a)}
  where
    merge f = \case
      Nothing -> PartialCall (fragmentId f) (maybe "" id (fragmentName f)) (maybe "" id (fragmentArguments f))
      Just (PartialCall i n args) ->
        PartialCall
          (maybe i Just (fragmentId f))
          (maybe n (n <>) (fragmentName f))
          (args <> maybe "" id (fragmentArguments f))

-- | Add a frame: its deltas, the end of the stream, or its failure. After the
-- first failure or @[DONE]@ nothing is added.
applyFrame :: Frame -> Assembly -> Assembly
applyFrame frame a
  | asDone a || asFailure a /= Nothing = a
  | otherwise = case frame of
      FrameDeltas ds -> strictFold (flip applyDelta) a ds
      FrameDone -> a {asDone = True}
      FrameError m -> a {asFailure = Just (StreamErrorFrame m)}
      FrameInvalid -> a {asFailure = Just StreamInvalidFrame}

-- | The 'Reply' of what was read so far, built the way 'LLM.Chat.parseReply'
-- builds it: the content (empty when none), the reasoning (none when blank),
-- the calls in index order (a call without an identifier is named
-- @call_N@ by its position, from 1), the finish reason and the usage.
assemblyReply :: Assembly -> Reply
assemblyReply a =
  Reply
    { replyModel = asModel a
    , replyContent = T.concat (reverse (asContent a))
    , replyReasoning = case T.concat (reverse (asReasoning a)) of
        r | T.all isSpace r -> Nothing
        r -> Just r
    , replyCalls =
        [ ToolCall
            { callId = case i of
                Just ident | not (T.all isSpace ident) -> ident
                _ -> "call_" <> T.pack (show position)
            , callName = name
            , callArguments = args
            }
        | (position, PartialCall i name args) <- zip [1 :: Int ..] (Map.elems (asCalls a))
        ]
    , replyFinishReason = asFinish a
    , replyUsage = asUsage a
    }

-- | Whether the stream ended properly: @[DONE]@ was read, or a finish reason
-- was (some servers close the body right after it).
assemblyFinished :: Assembly -> Bool
assemblyFinished a = asDone a || asFinish a /= Nothing

-- | Why a stream has no answer.
data StreamFailure
  = -- | The server sent an error object, with its message.
    StreamErrorFrame Text
  | -- | An event whose data is not a JSON object.
    StreamInvalidFrame
  | -- | The body ended with no @[DONE]@ and no finish reason.
    StreamCutOff
  deriving stock (Eq, Show)

-- | The result of an assembly once the body has ended: the 'Reply', or why
-- there is none.
finishAssembly :: Assembly -> Either StreamFailure Reply
finishAssembly a = case asFailure a of
  Just failure -> Left failure
  Nothing
    | assemblyFinished a -> Right (assemblyReply a)
    | otherwise -> Left StreamCutOff

-- | The whole fold on a list of body pieces, however they were cut.
--
-- @
-- streamReply [\"data: {\\\"choices\\\":[{\\\"delta\\\":{\\\"content\\\":\\\"Hi\\\"}}]}\\n\\n\", \"data: [DONE]\\n\\n\"]
-- @
streamReply :: [ByteString] -> Either StreamFailure Reply
streamReply pieces = finishAssembly (strictFold (flip applyFrame) afterBody (map readFrame final))
  where
    (afterBody, final) = (go emptySse emptyAssembly pieces)
    go st a [] = (a, finishSse st)
    go st a (p : ps) =
      let (events, st') = feedSse p st
       in go st' (strictFold (flip applyFrame) a (map readFrame events)) ps

-- ---------------------------------------------------------------------------
-- What a caller decides

-- | What the callback of a streaming call says after a delta.
data StreamControl
  = -- | Go on reading.
    KeepReading
  | -- | Close the response now; the call returns what was assembled.
    StopReading
  deriving stock (Eq, Show)

-- | What a streaming call returned.
data Streamed = Streamed
  { streamedReply :: Reply
  -- ^ The answer, complete or as far as it got.
  , streamedStopped :: Bool
  -- ^ True when the callback asked to stop and the answer is partial: it
  -- has no finish reason unless one was read.
  }
  deriving stock (Eq, Show)

-- A strict left fold (Prelude has one only from base 4.20).
strictFold :: (b -> a -> b) -> b -> [a] -> b
strictFold f = go
  where
    go !acc = \case
      [] -> acc
      x : xs -> go (f acc x) xs
