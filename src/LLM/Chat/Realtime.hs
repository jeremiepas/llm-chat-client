-- |
-- A Realtime session: one WebSocket connection per conversation with an
-- OpenAI-compatible Realtime endpoint.
--
-- Only some servers serve @\/v1\/realtime@: OpenAI, a LiteLLM proxy in front of it, and llama.cpp
-- from build b12129. vLLM does not, and a session opened on it fails with a 'RealtimeFailure'.
-- llama.cpp takes PCM16 at 16000 Hz in and gives PCM16 at 24000 Hz out (read the rates from the
-- @session.created@ event), has no server turn detection (commit the audio yourself), and accepts
-- only session update, append, commit, clear, item create (user text and function output),
-- response create and cancel. Opening is bounded by the timeout of the endpoint, and closing waits
-- at most one second for a stuck send. 'receiveRawFrame' and 'sendRawEvent' relay frames the library
-- does not model. Failures are
-- values, never exceptions (an asynchronous exception excepted), and none contains the API key or
-- the host of the endpoint. The events are in "LLM.Chat.Realtime.Event".
module LLM.Chat.Realtime
  ( -- * Session URL
    realtimeUrl

    -- * Sessions
  , Session
  , RealtimeFailure (..)
  , openRealtime
  , closeRealtime
  , withRealtime
  , sendEvent
  , receiveEvent
  , receiveRawFrame
  , sendRawEvent

    -- * Voice-loop helpers
  , appendAudio
  , audioDeltaBytes
  , commitAudio
  , clearAudio
  , requestResponse
  , requestResponseWith
  , cancelResponse
  , answerFunctionCall
  ) where

import Control.Concurrent (ThreadId, forkIO, forkIOWithUnmask, killThread)
import Control.Concurrent.MVar
  ( MVar
  , modifyMVar
  , newEmptyMVar
  , newMVar
  , putMVar
  , takeMVar
  , tryPutMVar
  , withMVar
  )
import Control.Exception
  ( SomeAsyncException
  , SomeException
  , fromException
  , mask
  , mask_
  , onException
  , throwIO
  , try
  , finally
  )
import System.Timeout (timeout)
import Control.Monad (void)
import Data.Aeson (Object, Value (..), encode, toJSON)
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString.Base64 qualified as B64
import Data.ByteString.Lazy qualified as LBS
import Data.CaseInsensitive qualified as CI
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8With, encodeUtf8)
import Data.Text.Encoding.Error (lenientDecode)
import Data.Text.Read qualified as TR
import LLM.Chat.Client (Endpoint (..), endpointSecrets, redact)
import LLM.Chat.Realtime.Event
  ( ClientEvent (..)
  , ConversationItem (..)
  , ResponseConfig
  , ServerEvent (..)
  , decodeServerEvent
  , responseObject
  )
import Network.HTTP.Types.URI (urlEncode)
import Network.WebSockets qualified as WS
import Wuss qualified as Wuss

-- | Why a session could not be opened, used or read. No text in it contains the API key or the
-- host of the endpoint.
data RealtimeFailure
  = -- | The base URL cannot give a WebSocket URL; nothing was connected.
    RealtimeNotConfigured Text
  | -- | The server refused the upgrade, with its HTTP status.
    RealtimeRefused Int Text
  | -- | The connection is closed, with the close code and reason (1006 when there was none).
    RealtimeClosed Int Text
  | -- | A frame that is binary, is not JSON, or does not match its @type@.
    RealtimeBadFrame Text
  | -- | Any other failure of the connection.
    RealtimeConnectionFailed Text
  deriving stock (Eq, Show)

-- | An open session. Safe to share between threads.
data Session = Session
  { sessionConnection :: WS.Connection
  , sessionSendLock :: MVar ()
  , sessionClosed :: MVar Bool
  , sessionRelease :: MVar ()
  , sessionSecrets :: [Text]
  , sessionTransport :: ThreadId
  }

-- | Open a session on the endpoint for a model. The handshake carries
-- @Authorization: Bearer \<key\>@ when the endpoint has a key, and every extra header of the
-- endpoint; it carries no @OpenAI-Beta@ header. A failure is a 'Left', never an exception, except an
-- asynchronous one. The handshake is abandoned after 'endpointTimeoutSeconds' seconds.
openRealtime :: Endpoint -> Text -> IO (Either RealtimeFailure Session)
openRealtime endpoint model =
  case realtimeUrl (endpointBaseUrl endpoint) model of
    Left reason -> pure (Left (RealtimeNotConfigured reason))
    Right url -> do
      let (secure, host, port, path) = splitUrl url
          secrets = endpointSecrets endpoint
          headers =
            [("Authorization", "Bearer " <> key) | Just key <- [endpointApiKey endpoint], not (T.null key)]
              <> endpointHeaders endpoint
          wsHeaders = [(CI.mk (encodeUtf8 n), encodeUtf8 v) | (n, v) <- headers]
          run
            | secure = Wuss.runSecureClientWith host (fromIntegral port) path WS.defaultConnectionOptions wsHeaders
            | otherwise = WS.runClientWith host port path WS.defaultConnectionOptions wsHeaders
      ready <- newEmptyMVar
      release <- newEmptyMVar
      -- Masked from here to the hand-off, so no asynchronous exception falls between the
      -- connection being ready and the caller owning it; the transport thread runs unmasked.
      mask_ $ do
        tid <- forkIOWithUnmask $ \unmask -> unmask $ do
          r <- try (run (\conn -> putMVar ready (Right conn) >> takeMVar release))
          case r of
            Left e -> () <$ tryPutMVar ready (Left (failureOf secrets e))
            Right () -> pure ()
        waited <- timeout (max 1 (endpointTimeoutSeconds endpoint) * 1000000) (takeMVar ready) `onException` killThread tid
        case waited of
          Nothing -> do
            killThread tid
            pure
              ( Left
                  ( RealtimeConnectionFailed
                      ("the session did not open within " <> T.pack (show (max 1 (endpointTimeoutSeconds endpoint))) <> " seconds")
                  )
              )
          Just (Left failure) -> pure (Left failure)
          Just (Right conn) -> do
            lock <- newMVar ()
            closed <- newMVar False
            pure (Right (Session conn lock closed release secrets tid))

-- | Close a session with a normal close frame. It waits at most one second for the send lock, so a
-- stuck send does not hold it, and it always releases the transport, which closes the socket. Safe to
-- call more than once; later calls do nothing.
closeRealtime :: Session -> IO ()
closeRealtime session = do
  first <- modifyMVar (sessionClosed session) (\closed -> pure (True, not closed))
  if first
    then do
      sent <- attempt (timeout 1000000 (withMVar (sessionSendLock session) (\() -> WS.sendClose (sessionConnection session) ("" :: Text))))
        `finally` putMVar (sessionRelease session) ()
      -- A send that holds the lock and does not return keeps the socket from closing under it:
      -- the transport thread is stopped, which closes the socket and fails that send.
      case sent of
        Right (Just ()) -> pure ()
        _ -> void (forkIO (killThread (sessionTransport session)))
    else pure ()

-- | Open a session, run the body, and close the session on every exit of the body, including an
-- exception, which reaches the caller unchanged.
withRealtime :: Endpoint -> Text -> (Session -> IO a) -> IO (Either RealtimeFailure a)
withRealtime endpoint model body = mask $ \restore ->
  openRealtime endpoint model >>= \case
    Left failure -> pure (Left failure)
    Right session -> (Right <$> restore (body session)) `finally` closeRealtime session

-- | Send one event. Safe to call from several threads: the frames of two events do not interleave.
sendEvent :: Session -> ClientEvent -> IO (Either RealtimeFailure ())
sendEvent session event = sendEvents session [event]

-- Send events one after the other under one hold of the send lock.
sendEvents :: Session -> [ClientEvent] -> IO (Either RealtimeFailure ())
sendEvents session events =
  fmap (either (Left . failureOf (sessionSecrets session)) Right) . attempt $
    withMVar (sessionSendLock session) $ \() ->
      mapM_ (WS.sendTextData (sessionConnection session) . encode . toJSON) events

-- | The next server event, in the order the server sent it. A binary frame, a frame that is not
-- JSON and a frame whose fields do not match its @type@ are a 'RealtimeBadFrame', and the session
-- stays usable. A broken WebSocket frame is a 'RealtimeConnectionFailed': the stream cannot be read
-- further.
receiveEvent :: Session -> IO (Either RealtimeFailure ServerEvent)
receiveEvent session = do
  r <- attempt (WS.receiveDataMessage (sessionConnection session))
  pure $ case r of
    Left e -> Left (failureOf secrets e)
    Right (WS.Binary _) -> Left (RealtimeBadFrame "binary frame")
    Right (WS.Text bytes _) ->
      either (Left . RealtimeBadFrame . redact secrets) Right (decodeServerEvent bytes)
  where
    secrets = sessionSecrets session

-- | The bytes of the next text frame, as the server sent them and without decoding, for a facade
-- that forwards frames. A binary frame is a 'RealtimeBadFrame'; other failures are as for
-- 'receiveEvent'.
receiveRawFrame :: Session -> IO (Either RealtimeFailure LBS.ByteString)
receiveRawFrame session = do
  r <- attempt (WS.receiveDataMessage (sessionConnection session))
  pure $ case r of
    Left e -> Left (failureOf (sessionSecrets session) e)
    Right (WS.Binary _) -> Left (RealtimeBadFrame "binary frame")
    Right (WS.Text bytes _) -> Right bytes

-- | Send a JSON object as it is, for a client event the library does not model, under the send
-- lock. An object without a string @type@ is refused with a 'RealtimeBadFrame' and nothing is
-- sent.
sendRawEvent :: Session -> Object -> IO (Either RealtimeFailure ())
sendRawEvent session event = case KM.lookup "type" event of
  Just (String _) ->
    fmap (either (Left . failureOf (sessionSecrets session)) Right) . attempt $
      withMVar (sessionSendLock session) $ \() ->
        WS.sendTextData (sessionConnection session) (encode (Object event))
  _ -> pure (Left (RealtimeBadFrame "the event has no string type"))

-- | Send raw audio bytes as @input_audio_buffer.append@, base64-encoded.
appendAudio :: Session -> ByteString -> IO (Either RealtimeFailure ())
appendAudio session bytes =
  sendEvent session (InputAudioBufferAppend Nothing (decodeUtf8With lenientDecode (B64.encode bytes)))

-- | The raw bytes of the base64 audio of a @response.output_audio.delta@ event. 'Nothing' for every
-- other event and for audio that does not decode.
audioDeltaBytes :: ServerEvent -> Maybe ByteString
audioDeltaBytes = \case
  OutputAudioDelta _ _ _ _ _ audio -> either (const Nothing) Just (B64.decode (encodeUtf8 audio))
  _ -> Nothing

-- | Send @input_audio_buffer.commit@.
commitAudio :: Session -> IO (Either RealtimeFailure ())
commitAudio session = sendEvent session (InputAudioBufferCommit Nothing)

-- | Send @input_audio_buffer.clear@.
clearAudio :: Session -> IO (Either RealtimeFailure ())
clearAudio session = sendEvent session (InputAudioBufferClear Nothing)

-- | Send @response.create@ with no overrides.
requestResponse :: Session -> IO (Either RealtimeFailure ())
requestResponse session = sendEvent session (ResponseCreate Nothing Nothing)

-- | Send @response.create@ with the overrides of a 'ResponseConfig' as its @response@ object.
requestResponseWith :: Session -> ResponseConfig -> IO (Either RealtimeFailure ())
requestResponseWith session config =
  sendEvent session (ResponseCreate Nothing (Just (responseObject config)))

-- | Send @response.cancel@ for the response in progress.
cancelResponse :: Session -> IO (Either RealtimeFailure ())
cancelResponse session = sendEvent session (ResponseCancel Nothing Nothing)

-- | Answer a function call: send @conversation.item.create@ holding a @function_call_output@ for the
-- call id with the output text, then @response.create@. Both frames go out under one hold of the
-- send lock, so no event of another thread comes between them.
answerFunctionCall :: Session -> Text -> Text -> IO (Either RealtimeFailure ())
answerFunctionCall session callId output =
  sendEvents
    session
    [ ConversationItemCreate Nothing Nothing (FunctionCallOutput callId output)
    , ResponseCreate Nothing Nothing
    ]

-- Run an action; an asynchronous exception is rethrown, any other becomes a 'Left'.
attempt :: IO a -> IO (Either SomeException a)
attempt action =
  try action >>= \case
    Left e | Just async <- fromException e -> throwIO (async :: SomeAsyncException)
    r -> pure r

failureOf :: [Text] -> SomeException -> RealtimeFailure
failureOf secrets e
  | Just (WS.CloseRequest code reason) <- fromException e =
      RealtimeClosed (fromIntegral code) (clean (decodeUtf8With lenientDecode (LBS.toStrict reason)))
  | Just WS.ConnectionClosed <- fromException e = RealtimeClosed 1006 "connection closed"
  | Just (WS.ParseException _) <- fromException e = RealtimeConnectionFailed "malformed WebSocket frame"
  | Just (WS.UnicodeException _) <- fromException e = RealtimeBadFrame "invalid UTF-8 in a frame"
  | Just (WS.RequestRejected _ response) <- fromException e =
      RealtimeRefused (WS.responseCode response) "the server refused the WebSocket upgrade"
  | Just (WS.MalformedResponse response _) <- fromException e
  , code <- WS.responseCode response
  , code /= 101 =
      RealtimeRefused code "the server refused the WebSocket upgrade"
  | Just (_ :: WS.HandshakeException) <- fromException e =
      RealtimeConnectionFailed "the WebSocket handshake failed"
  | otherwise = RealtimeConnectionFailed "the connection to the endpoint failed"
  where
    clean = redact secrets

-- Whether the URL is wss, its host, port and path with query.
splitUrl :: Text -> (Bool, String, Int, String)
splitUrl url = (secure, T.unpack host, port, T.unpack path)
  where
    (scheme, rest) = T.breakOn "://" url
    secure = scheme == "wss"
    (authority, path0) = T.breakOn "/" (T.drop 3 rest)
    path = if T.null path0 then "/" else path0
    defaultPort = if secure then 443 else 80
    (hostPart, portPart) = T.breakOnEnd ":" authority
    (host, port)
      -- An IPv6 literal: the brackets are not part of the host.
      | Just inner <- T.stripPrefix "[" authority
      , (literal, after) <- T.breakOn "]" inner =
          (literal, portOf (T.drop 1 after) defaultPort)
      | otherwise = case TR.decimal portPart of
          Right (n, "") | not (T.null hostPart) -> (T.dropEnd 1 hostPart, n)
          _ -> (authority, defaultPort)
    portOf text fallback = case T.stripPrefix ":" text of
      Just digits | Right (n, "") <- TR.decimal digits -> n
      _ -> fallback

-- | The WebSocket URL of a session, from the address of an endpoint and a
-- model name. The scheme @http@ becomes @ws@ and @https@ becomes @wss@; @ws@
-- and @wss@ are kept. The path is @\/v1\/realtime@, without @\/v1@ twice, and
-- the model is the percent-encoded query parameter @model@. Any other scheme,
-- or an address that is not a URL, gives @Left@ with a reason that does not
-- repeat the address.
realtimeUrl :: Text -> Text -> Either Text Text
realtimeUrl address model =
  case T.breakOn "://" (T.strip address) of
    (_, "") -> Left "the base URL is not a URL"
    (scheme, rest) -> do
      wsScheme <- mapScheme (T.toLower scheme)
      let remainder = T.drop 3 rest
          authority = T.takeWhile (`notElem` ['/', '?', '#']) remainder
      if T.null authority || T.isPrefixOf ":" authority
        then Left "the base URL has no host"
        else
          if T.any (== '@') authority
            then Left "the base URL must not hold credentials"
            else Right (wsScheme <> "://" <> realtimePath remainder <> "?model=" <> percentEncode model)
  where
    percentEncode = decodeUtf8With lenientDecode . urlEncode True . encodeUtf8

mapScheme :: Text -> Either Text Text
mapScheme scheme = case scheme of
  "http" -> Right "ws"
  "https" -> Right "wss"
  "ws" -> Right "ws"
  "wss" -> Right "wss"
  _ -> Left "the base URL scheme is not http, https, ws or wss"

realtimePath :: Text -> Text
realtimePath remainder
  | "/v1" `T.isSuffixOf` base = base <> "/realtime"
  | otherwise = base <> "/v1/realtime"
  where
    base = T.dropWhileEnd (== '/') remainder
