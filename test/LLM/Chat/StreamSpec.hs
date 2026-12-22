module LLM.Chat.StreamSpec (spec) where

import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (ErrorCall (..), throwIO)
import Data.Aeson (Value (..), encode, object, (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types (Pair)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Data.Text qualified as T
import LLM.Chat hiding (Reply)
import LLM.Chat.Client
import LLM.Chat.FakeHttp
import LLM.Chat.Stream
import System.Timeout (timeout)
import Test.Hspec
import Test.QuickCheck

-- ---------------------------------------------------------------------------
-- Building streams

json :: Value -> ByteString
json = LBS.toStrict . encode

event :: Value -> ByteString
event v = "data: " <> json v <> "\n\n"

chunkOf :: [Pair] -> ByteString
chunkOf delta = event (object ["choices" .= [object ["delta" .= object delta]]])

content :: Text -> ByteString
content t = chunkOf ["content" .= t]

finish :: Text -> ByteString
finish r = event (object ["choices" .= [object ["delta" .= object [], "finish_reason" .= r]]])

usageChunk :: ByteString
usageChunk = event (object ["choices" .= ([] :: [Value]), "usage" .= object ["prompt_tokens" .= (3 :: Int), "completion_tokens" .= (2 :: Int), "total_tokens" .= (5 :: Int)]])

done :: ByteString
done = "data: [DONE]\n\n"

sseHeaders :: [(ByteString, ByteString)]
sseHeaders = [("Content-Type", "text/event-stream")]

chunked :: [Chunk] -> Reply
chunked = Reply 200 sseHeaders . Chunked

request :: ModelRequest
request =
  ModelRequest
    { requestModel = "m"
    , requestMessages = [UserMessage "hi"]
    , requestTools = []
    , requestSampling = mempty
    , requestThinking = True
    , requestMaxTokens = 16
    , requestNoFallback = False
    }

contentOf :: Delta -> Maybe Text
contentOf (ContentDelta t) = Just t
contentOf _ = Nothing

-- ---------------------------------------------------------------------------
-- Generated answers

data Case = Case
  { caseContent :: [Text]
  , caseReasoning :: [Text]
  , caseCalls :: [(Maybe Text, Text, [Text])]
  , caseUsage :: Bool
  }
  deriving stock (Show)

word :: Gen Text
word = T.pack <$> listOf1 (elements "abc é\n\"\\x1")

ident :: Gen Text
ident = T.pack <$> listOf1 (elements "abcdef0123456789")

instance Arbitrary Case where
  arbitrary =
    Case
      <$> listOf word
      <*> listOf word
      <*> resize 3 (listOf ((,,) <$> oneof [pure Nothing, Just <$> ident] <*> ident <*> listOf word))
      <*> arbitrary

streamedBytes :: Case -> [ByteString]
streamedBytes c =
  [chunkOf ["role" .= ("assistant" :: Text)] | True]
    <> map content (caseContent c)
    <> [chunkOf ["reasoning_content" .= t] | t <- caseReasoning c]
    <> concat
      [ chunkOf ["tool_calls" .= [callPiece i ident' (Just name) Nothing]]
          : [chunkOf ["tool_calls" .= [callPiece i Nothing Nothing (Just a)]] | a <- args]
      | (i, (ident', name, args)) <- zip [0 :: Int ..] (caseCalls c)
      ]
    <> [finish "stop"]
    <> [usageChunk | caseUsage c]
    <> [done]
  where
    callPiece :: Int -> Maybe Text -> Maybe Text -> Maybe Text -> Value
    callPiece i ident' name args =
      object
        ( ["index" .= i]
            <> ["id" .= x | Just x <- [ident']]
            <> ["function" .= object (["name" .= x | Just x <- [name]] <> ["arguments" .= x | Just x <- [args]])]
        )

plainValue :: Case -> Value
plainValue c =
  object
    [ "choices"
        .= [ object
               [ "message"
                   .= object
                     ( ["content" .= T.concat (caseContent c) | not (null (caseContent c))]
                         <> ["reasoning_content" .= T.concat (caseReasoning c) | not (null (caseReasoning c))]
                         <> [ "tool_calls"
                                .= [ object (["id" .= x | Just x <- [ident']] <> ["function" .= object ["name" .= name, "arguments" .= T.concat args]])
                                   | (ident', name, args) <- caseCalls c
                                   ]
                            | not (null (caseCalls c))
                            ]
                     )
               , "finish_reason" .= ("stop" :: Text)
               ]
           ]
    ]
    `withUsage` caseUsage c

withUsage :: Value -> Bool -> Value
withUsage (Object o) True = Object (KM.insert "usage" (object ["prompt_tokens" .= (3 :: Int), "completion_tokens" .= (2 :: Int), "total_tokens" .= (5 :: Int)]) o)
withUsage v _ = v

-- Cut a byte string at the given points.
cutAt :: [Int] -> ByteString -> [ByteString]
cutAt points = go points
  where
    go [] rest = [rest]
    go (p : ps) rest =
      let k = abs p `mod` (BS.length rest + 1)
       in BS.take k rest : go ps (BS.drop k rest)

eventsOf :: [ByteString] -> [Text]
eventsOf pieces =
  let (evs, st) = foldl (\(acc, s) p -> let (e, s') = feedSse p s in (acc <> e, s')) ([], emptySse) pieces
   in evs <> finishSse st

-- ---------------------------------------------------------------------------

spec :: Spec
spec = do
  framing
  assembling
  loopback

framing :: Spec
framing = describe "Server-Sent Events framing" $ do
  it "reads data fields, joins several data lines and drops comments and other fields" $
    eventsOf [": keep-alive\n\nevent: x\nid: 7\ndata: a\ndata:b\n\n:ping\n\ndata: c\n\n"] `shouldBe` ["a\nb", "c"]
  it "reads CRLF, CR and LF line ends" $ do
    eventsOf ["data: a\r\n\r\ndata: b\r\rdata: c\n\n"] `shouldBe` ["a", "b", "c"]
  it "keeps a pending CR across chunks (CR LF split in two)" $
    eventsOf ["data: a\r", "\n\r", "\ndata: b\n\n"] `shouldBe` ["a", "b"]
  it "holds a frame split in the middle of a character" $ do
    let bytes = "data: \195\169\n\n"
    eventsOf [BS.take 7 bytes, BS.drop 7 bytes] `shouldBe` ["\233"]
  it "dispatches the last event of a body that ends without a blank line" $
    eventsOf ["data: [DONE]"] `shouldBe` ["[DONE]"]
  it "any re-chunking of the bytes gives the same events" $
    property $ \c points sep ->
      let terminator = [("\n" :: ByteString), "\r\n", "\r"] !! (sep `mod` 3)
          whole = BS.intercalate terminator (BC.split '\n' (BS.concat (streamedBytes c)))
       in eventsOf (cutAt points whole) === eventsOf [whole]

assembling :: Spec
assembling = describe "assembling a reply" $ do
  it "the assembled reply equals parseReply of the non-streamed answer" $
    property $ \c ->
      let streamed = streamReply (streamedBytes c)
          plain = parseReply (plainValue c)
       in either (const Nothing) (\r -> Just r {replyModel = Nothing}) streamed === either (const Nothing) Just plain
  it "the same with any cut of the bytes" $
    property $ \c points ->
      streamReply (cutAt points (BS.concat (streamedBytes c))) === streamReply (streamedBytes c)
  it "assembles tool calls by index, interleaved, with a default identifier" $ do
    let frame :: Int -> Maybe Text -> Maybe Text -> ByteString
        frame i name args =
          chunkOf ["tool_calls" .= [object (["index" .= i] <> ["function" .= object (["name" .= n | Just n <- [name]] <> ["arguments" .= a | Just a <- [args]])])]]
        withId = event (object ["choices" .= [object ["delta" .= object ["tool_calls" .= [object ["index" .= (0 :: Int), "id" .= ("c0" :: Text)]]]]]])
    fmap replyCalls (streamReply [frame 1 (Just "b") Nothing, withId, frame 0 (Just "a") (Just "{\"x\":"), frame 1 Nothing (Just "{}"), frame 0 Nothing (Just "1}"), finish "tool_calls", done])
      `shouldBe` Right [ToolCall "c0" "a" "{\"x\":1}", ToolCall "call_2" "b" "{}"]
  it "keeps the finish reason, so that a truncated answer is truncated" $
    fmap replyTruncated (streamReply [content "a", finish "length", done]) `shouldBe` Right True
  it "reads the model and the usage" $
    fmap (\r -> (replyModel r, replyUsage r)) (streamReply [event (object ["model" .= ("mm" :: Text), "choices" .= [object ["delta" .= object ["content" .= ("a" :: Text)]]]]), finish "stop", usageChunk, done])
      `shouldBe` Right (Just "mm", Just (Usage (Just 3) (Just 2) (Just 5)))
  it "reads reasoning_content as parseReply does, and none when blank" $ do
    fmap replyReasoning (streamReply [chunkOf ["reasoning_content" .= ("think" :: Text)], chunkOf ["reasoning_content" .= (" ing" :: Text)], finish "stop", done]) `shouldBe` Right (Just "think ing")
    fmap replyReasoning (streamReply [chunkOf ["reasoning_content" .= (" " :: Text)], finish "stop", done]) `shouldBe` Right Nothing
  it "reports an error frame, an invalid frame and a cut body" $ do
    streamReply [content "a", event (object ["error" .= object ["message" .= ("boom" :: Text)]])] `shouldBe` Left (StreamErrorFrame "boom")
    streamReply ["data: not json\n\n"] `shouldBe` Left StreamInvalidFrame
    streamReply [content "a"] `shouldBe` Left StreamCutOff
    fmap replyContent (streamReply [content "a", finish "stop"]) `shouldBe` Right "a"

loopback :: Spec
loopback = describe "streamChatCompletion" $ do
  let run endpoint callback = do
        client <- newClient endpoint
        streamChatCompletion defaultRequestOptions client request callback
      keep = pure KeepReading

  it "delivers each delta before the answer ends, and sends stream with include_usage" $ do
    gate <- newEmptyMVar
    withFakeHttp (chunked [Chunk (content "Hel"), WaitFor gate, Chunk (content "lo" <> finish "stop" <> usageChunk <> done)]) $ \endpoint received -> do
      seen <- newIORef []
      result <- timeout 5000000 $ run endpoint $ \delta -> do
        modifyIORef' seen (delta :)
        case delta of
          ContentDelta "Hel" -> putMVar gate ()
          _ -> pure ()
        keep
      deltas <- reverse <$> readIORef seen
      map contentOf deltas `shouldBe` [Just "Hel", Just "lo", Nothing, Nothing]
      last deltas `shouldBe` UsageDelta (Usage (Just 3) (Just 2) (Just 5))
      fmap (fmap (replyContent . streamedReply)) result `shouldBe` Just (Right "Hello")
      fmap (fmap streamedStopped) result `shouldBe` Just (Right False)
      sent <- received
      receivedBody sent `shouldSatisfy` BS.isInfixOf "\"stream\":true,\"stream_options\":{\"include_usage\":true}"
      receivedPath sent `shouldBe` "/v1/chat/completions"

  it "assembles tool-call fragments split anywhere" $ do
    let bytes = BS.concat [chunkOf ["tool_calls" .= [object ["index" .= (0 :: Int), "id" .= ("c1" :: Text), "function" .= object ["name" .= ("finish" :: Text), "arguments" .= ("" :: Text)]]]], chunkOf ["tool_calls" .= [object ["index" .= (0 :: Int), "function" .= object ["arguments" .= ("{\"a\":1}" :: Text)]]]], finish "tool_calls", done]
    withFakeHttp (chunked (map Chunk (cutAt [5, 17, 3, 40, 9] bytes))) $ \endpoint _ -> do
      result <- run endpoint (const keep)
      fmap (replyCalls . streamedReply) result `shouldBe` Right [ToolCall "c1" "finish" "{\"a\":1}"]

  it "stops when the callback says so: closes the connection and returns the partial reply" $ do
    closed <- newEmptyMVar
    withFakeHttp (chunked [Chunk (content "a" <> content "b"), UntilClosed closed]) $ \endpoint _ -> do
      result <- timeout 5000000 (run endpoint (\_ -> pure StopReading))
      fmap (fmap (\s -> (replyContent (streamedReply s), streamedStopped s))) result `shouldBe` Just (Right ("a", True))
      timeout 5000000 (takeMVar closed) `shouldReturn` Just ()

  it "propagates an exception of the callback after closing the response" $ do
    closed <- newEmptyMVar
    withFakeHttp (chunked [Chunk (content "a"), UntilClosed closed]) $ \endpoint _ -> do
      timeout 5000000 (run endpoint (\_ -> throwIO (ErrorCall "boom"))) `shouldThrow` errorCall "boom"
      timeout 5000000 (takeMVar closed) `shouldReturn` Just ()

  it "an outer timeout stops a stream that sends nothing, and closes the response" $ do
    closed <- newEmptyMVar
    withFakeHttp (chunked [Chunk (content "a"), UntilClosed closed]) $ \endpoint _ -> do
      timeout 300000 (run endpoint (const keep)) `shouldReturn` Nothing
      timeout 5000000 (takeMVar closed) `shouldReturn` Just ()

  it "an error object in a data frame is CallBadAnswer, without the key" $
    withFakeHttp (chunked [Chunk (content "a" <> event (object ["error" .= object ["message" .= ("bad key sk-secret-1" :: Text)]]))]) $ \endpoint _ -> do
      result <- run endpoint {endpointApiKey = Just "sk-secret-1"} (const keep)
      result `shouldBe` Left (CallBadAnswer "the endpoint reported an error while streaming: bad key <redacted>")

  it "a status that is not a success before any frame is a refusal" $
    withFakeHttp (Reply 429 [("Content-Type", "application/json")] (Whole "{\"error\":{\"message\":\"slow down\"}}")) $ \endpoint _ -> do
      calls <- newIORef (0 :: Int)
      result <- run endpoint (\_ -> modifyIORef' calls (+ 1) >> keep)
      result `shouldBe` Left (CallRefused 429 RejectedOther "slow down")
      readIORef calls `shouldReturn` 0

  it "a body that ends without [DONE] and without a finish reason is an endpoint failure with the partial deltas delivered" $
    withFakeHttp (chunked [Chunk (content "a")]) $ \endpoint _ -> do
      seen <- newIORef []
      result <- run endpoint (\d -> modifyIORef' seen (d :) >> keep)
      result `shouldBe` Left (CallEndpoint (EndpointDown "the endpoint closed the connection in the middle of its answer"))
      readIORef seen `shouldReturn` [ContentDelta "a"]

  it "a body that ends after a finish reason, without [DONE], is complete" $
    withFakeHttp (chunked [Chunk (content "a" <> finish "stop")]) $ \endpoint _ -> do
      result <- run endpoint (const keep)
      fmap (replyContent . streamedReply) result `shouldBe` Right "a"

  it "a data frame that is not JSON is CallBadAnswer" $
    withFakeHttp (chunked [Chunk "data: nope\n\n"]) $ \endpoint _ -> do
      result <- run endpoint (const keep)
      result `shouldBe` Left (CallBadAnswer "the stream holds an event that is not JSON")

  it "an endpoint that ignores stream and answers plain JSON is read like chatCompletion" $ do
    let plain = "{\"model\":\"m\",\"choices\":[{\"message\":{\"content\":\"hi\"},\"finish_reason\":\"stop\"}]}"
    withFakeHttp (jsonReply plain) $ \endpoint _ -> do
      calls <- newIORef (0 :: Int)
      result <- run endpoint (\_ -> modifyIORef' calls (+ 1) >> keep)
      fmap (replyContent . streamedReply) result `shouldBe` Right "hi"
      fmap (replyModel . streamedReply) result `shouldBe` Right (Just "m")
      fmap streamedStopped result `shouldBe` Right False
      readIORef calls `shouldReturn` 0

  it "plain JSON that is an error object is CallBadAnswer; text that is neither is too" $ do
    withFakeHttp (jsonReply "{\"error\":{\"message\":\"nope\"}}") $ \endpoint _ -> do
      result <- run endpoint (const keep)
      result `shouldSatisfy` either (\case CallBadAnswer m -> "nope" `T.isInfixOf` m; _ -> False) (const False)
    withFakeHttp (jsonReply "hello") $ \endpoint _ ->
      run endpoint (const keep) `shouldReturn` Left (CallBadAnswer "the response is neither a stream nor valid JSON")
