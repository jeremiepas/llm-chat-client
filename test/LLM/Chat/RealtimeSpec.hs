module LLM.Chat.RealtimeSpec (spec, withServer, drainingServer) where

import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar, tryTakeMVar)
import Control.Exception (Exception, SomeException, bracket, finally, fromException, throwIO, try)
import Control.Monad (forM, forM_, forever, replicateM, void)
import Data.ByteString (ByteString)
import Data.Aeson (Value (..), decode, encode, object, (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T
import LLM.Chat.Client (Endpoint (..), defaultEndpoint)
import LLM.Chat.Realtime
  ( RealtimeFailure (..)
  , answerFunctionCall
  , appendAudio
  , audioDeltaBytes
  , closeRealtime
  , openRealtime
  , realtimeUrl
  , receiveEvent
  , sendEvent
  , withRealtime
  )
import LLM.Chat.Realtime qualified as Realtime
import LLM.Chat.Realtime.Event
  ( AudioFormat (..)
  , ClientEvent (..)
  , ServerError (..)
  , ServerEvent (..)
  , TurnDetection (..)
  , SessionConfig (..)
  , defaultSessionConfig
  , sessionObject
  )
import Network.Socket qualified as N
import Network.WebSockets qualified as WS
import Test.Hspec

data BodyFailed = BodyFailed
  deriving stock (Eq, Show)

instance Exception BodyFailed

-- A loopback WebSocket server that serves one connection with the handler, and the endpoint that
-- points at it.
withServer :: (WS.PendingConnection -> IO ()) -> (Endpoint -> IO a) -> IO a
withServer handler act = bracket open N.close $ \sock -> do
  port <- N.socketPort sock
  tid <- forkIO . void . try @SomeException $ do
    (conn, _) <- N.accept sock
    (WS.makePendingConnection conn WS.defaultConnectionOptions >>= handler) `finally` N.close conn
  act (defaultEndpoint ("http://127.0.0.1:" <> showText port) `withKey` "sk-test")
    `finally` killThread tid
  where
    open = do
      sock <- N.socket N.AF_INET N.Stream N.defaultProtocol
      N.bind sock (N.SockAddrInet 0 (N.tupleToHostAddress (127, 0, 0, 1)))
      N.listen sock 1
      pure sock
    showText = T.pack . show
    withKey e k = e {endpointApiKey = Just k, endpointHeaders = [("X-Trace", "1")]}

-- A server that accepts the upgrade and reads until the connection ends, handing out what ended it.
drainingServer :: MVar SomeException -> WS.PendingConnection -> IO ()
drainingServer ended pc = do
  conn <- WS.acceptRequest pc
  r <- try (forever (WS.receiveDataMessage conn))
  case r of
    Left e -> putMVar ended e
    Right () -> pure ()

-- The voice loop of the README, kept here so that it is compiled and run. Keep it in sync with the
-- README block (only the audio capture and output differ).
voiceLoop :: Endpoint -> IO ()
voiceLoop endpoint = do
  result <- withRealtime endpoint "gpt-realtime" $ \session -> do
    void (sendEvent session (SessionUpdate Nothing (sessionObject config)))
    void (forkIO (microphone session))
    speaker session
  either print pure result
  where
    config =
      defaultSessionConfig
        { sessionInstructions = Just "Answer briefly."
        , sessionOutputModalities = Just ["audio"]
        , sessionInputFormat = Just AudioPcm
        , sessionOutputFormat = Just AudioPcm
        , sessionVoice = Just "marin"
        , sessionTurnDetection = Just (Just (ServerVad Nothing Nothing (Just 500)))
        }

microphone :: Realtime.Session -> IO ()
microphone session = do
  chunk <- readChunk
  sent <- appendAudio session chunk
  either (const (pure ())) (const (microphone session)) sent

speaker :: Realtime.Session -> IO ()
speaker session = do
  received <- receiveEvent session
  case received of
    Left failure -> print failure
    Right event
      | Just bytes <- audioDeltaBytes event -> play bytes >> speaker session
    Right (FunctionCallArgumentsDone _ _ _ _ callId "get_time" _) ->
      answerFunctionCall session callId "14:05" >> speaker session
    Right _ -> speaker session

readChunk :: IO ByteString
readChunk = pure BS.empty

play :: ByteString -> IO ()
play _ = pure ()

spec :: Spec
spec = describe "LLM.Chat.Realtime" $ do
  it "the README voice loop ends when the server closes the session" $ do
    let handler pc = do
          conn <- WS.acceptRequest pc
          WS.sendCloseCode conn 1000 ("bye" :: T.Text)
          void (try @SomeException (forever (WS.receiveDataMessage conn)))
    withServer handler voiceLoop `shouldReturn` ()
  describe "realtimeUrl" $ do
    it "An https base URL becomes a wss URL" $
      realtimeUrl "https://gw.example.org" "gpt-realtime"
        `shouldBe` Right "wss://gw.example.org/v1/realtime?model=gpt-realtime"
    it "A base URL that already ends in /v1 does not get it twice" $
      realtimeUrl "http://127.0.0.1:4000/v1/" "gpt-realtime"
        `shouldBe` Right "ws://127.0.0.1:4000/v1/realtime?model=gpt-realtime"
    it "percent-encodes a model name with a space" $
      realtimeUrl "https://gw.example.org" "my model"
        `shouldBe` Right "wss://gw.example.org/v1/realtime?model=my%20model"
    it "keeps a ws base URL as it is" $
      realtimeUrl "ws://localhost:9000" "m"
        `shouldBe` Right "ws://localhost:9000/v1/realtime?model=m"
    it "refuses another scheme" $
      realtimeUrl "ftp://gw.example.org" "m" `shouldSatisfy` isLeft
    it "refuses an empty host" $ do
      realtimeUrl "http:///v1" "m" `shouldSatisfy` isLeft
      realtimeUrl "http://:8080" "m" `shouldSatisfy` isLeft
    it "refuses credentials in the base URL" $
      realtimeUrl "https://user:pw@gw.example.org" "m" `shouldSatisfy` isLeft
    it "refuses a text that is not a URL" $
      realtimeUrl "gw.example.org" "m" `shouldSatisfy` isLeft
  describe "openRealtime" $ do
    it "A base URL with another scheme is refused without a connection" $ do
      connected <- newEmptyMVar
      r <- withServer (\_ -> putMVar connected ()) $ \endpoint ->
        openRealtime endpoint {endpointBaseUrl = T.replace "http://" "ftp://" (endpointBaseUrl endpoint)} "m"
      case r of
        Left (RealtimeNotConfigured _) -> pure ()
        Left other -> expectationFailure ("unexpected failure: " <> show other)
        Right _ -> expectationFailure "a session was opened"
      tryTakeMVar connected `shouldReturn` Nothing
    it "sends no Authorization header for an empty API key" $ do
      request <- newEmptyMVar
      ended <- newEmptyMVar
      let handler pc = putMVar request (WS.pendingRequest pc) >> drainingServer ended pc
      withServer handler $ \endpoint -> do
        r <- openRealtime endpoint {endpointApiKey = Just ""} "m"
        either (expectationFailure . show) closeRealtime r
      req <- takeMVar request
      lookup "Authorization" (WS.requestHeaders req) `shouldBe` Nothing
    it "does not name the host when the connection cannot be made" $ do
      r <- openRealtime (defaultEndpoint "http://127.0.0.1:1") "m"
      case r of
        Left failure -> show failure `shouldSatisfy` (not . T.isInfixOf "127.0.0.1" . T.pack)
        Right _ -> expectationFailure "a session was opened"
    it "The handshake carries the path, the model and the key" $ do
      request <- newEmptyMVar
      ended <- newEmptyMVar
      let handler pc = putMVar request (WS.pendingRequest pc) >> drainingServer ended pc
      withServer handler $ \endpoint -> do
        r <- openRealtime endpoint "gpt-realtime"
        either (expectationFailure . show) closeRealtime r
      req <- takeMVar request
      WS.requestPath req `shouldBe` "/v1/realtime?model=gpt-realtime"
      lookup "Authorization" (WS.requestHeaders req) `shouldBe` Just "Bearer sk-test"
      lookup "X-Trace" (WS.requestHeaders req) `shouldBe` Just "1"
      lookup "OpenAI-Beta" (WS.requestHeaders req) `shouldBe` Nothing
  describe "failures" $ do
    it "A refused upgrade gives its status without the key" $ do
      let handler pc =
            WS.rejectRequestWith pc WS.defaultRejectRequest {WS.rejectCode = 401, WS.rejectMessage = "Unauthorized"}
      r <- withServer handler $ \endpoint -> openRealtime endpoint "m"
      case r of
        Left failure@(RealtimeRefused 401 _) -> do
          show failure `shouldSatisfy` (not . T.isInfixOf "sk-test" . T.pack)
          show failure `shouldSatisfy` (not . T.isInfixOf "127.0.0.1" . T.pack)
        Left other -> expectationFailure ("unexpected failure: " <> show other)
        Right _ -> expectationFailure "a session was opened"
    it "A server close is reported with its code" $ do
      let handler pc = do
            conn <- WS.acceptRequest pc
            WS.sendCloseCode conn 1011 ("overloaded" :: T.Text)
            void (try @SomeException (forever (WS.receiveDataMessage conn)))
      r <- withServer handler $ \endpoint ->
        withRealtime endpoint "m" receiveEvent
      r `shouldBe` Right (Left (RealtimeClosed 1011 "overloaded"))
    it "redacts the value of a secret extra header from a close reason" $ do
      let handler pc = do
            conn <- WS.acceptRequest pc
            WS.sendCloseCode conn 1008 ("bad key topsecret" :: T.Text)
            void (try @SomeException (forever (WS.receiveDataMessage conn)))
      r <- withServer handler $ \endpoint ->
        withRealtime endpoint {endpointHeaders = [("api-key", "topsecret")]} "m" receiveEvent
      case r of
        Right (Left (RealtimeClosed 1008 reason)) -> reason `shouldSatisfy` (not . T.isInfixOf "topsecret")
        other -> expectationFailure ("unexpected: " <> show other)
  describe "closeRealtime" $ do
    it "does not fail when called twice" $ do
      ended <- newEmptyMVar
      withServer (drainingServer ended) $ \endpoint -> do
        r <- openRealtime endpoint "m"
        case r of
          Left failure -> expectationFailure (show failure)
          Right session -> do
            closeRealtime session
            closeRealtime session `shouldReturn` ()
  describe "withRealtime" $ do
    it "withRealtime closes the session when its body throws" $ do
      ended <- newEmptyMVar
      (result, e) <- withServer (drainingServer ended) $ \endpoint -> do
        r <- try (withRealtime endpoint "m" (\_ -> throwIO BodyFailed :: IO ()))
        (,) r <$> takeMVar ended
      result `shouldBe` Left BodyFailed
      case fromException e of
        Just (WS.CloseRequest code _) -> code `shouldBe` 1000
        _ -> expectationFailure ("not a close request: " <> show e)
  describe "receiveEvent" $ do
    it "Events arrive in the order the server sent them" $ do
      let handler pc = do
            conn <- WS.acceptRequest pc
            mapM_
              (WS.sendTextData conn)
              [ "{\"type\":\"session.created\",\"event_id\":\"e1\",\"session\":{}}" :: LBS.ByteString
              , delta "e2" "Bon"
              , delta "e3" "jour"
              ]
            void (try @SomeException (forever (WS.receiveDataMessage conn)))
      events <- withServer handler $ \endpoint ->
        withRealtime endpoint "m" $ \session -> replicateM 3 (receiveEvent session)
      events
        `shouldBe` Right
          [ Right (SessionCreated "e1" mempty)
          , Right (OutputTextDelta "e2" "r1" "i1" 0 0 "Bon")
          , Right (OutputTextDelta "e3" "r1" "i1" 0 0 "jour")
          ]
    it "A malformed known event does not end the session" $ do
      let handler pc = do
            conn <- WS.acceptRequest pc
            WS.sendTextData conn ("{\"type\":\"response.output_audio.delta\",\"event_id\":\"e1\"}" :: LBS.ByteString)
            WS.sendTextData conn responseDone
            void (try @SomeException (forever (WS.receiveDataMessage conn)))
      (first, second) <- withServer handler $ \endpoint ->
        fmap (either (error . show) id) . withRealtime endpoint "m" $ \session ->
          (,) <$> receiveEvent session <*> receiveEvent session
      case first of
        Left (RealtimeBadFrame t) -> t `shouldSatisfy` T.isInfixOf "response.output_audio.delta"
        other -> expectationFailure ("unexpected: " <> show other)
      case second of
        Right (ResponseDone "e2" _) -> pure ()
        other -> expectationFailure ("unexpected: " <> show other)
    it "A binary frame is a bad frame and the session stays usable" $ do
      let handler pc = do
            conn <- WS.acceptRequest pc
            WS.sendBinaryData conn ("\0\1\2" :: LBS.ByteString)
            WS.sendTextData conn responseDone
            void (try @SomeException (forever (WS.receiveDataMessage conn)))
      (first, second) <- withServer handler $ \endpoint ->
        fmap (either (error . show) id) . withRealtime endpoint "m" $ \session ->
          (,) <$> receiveEvent session <*> receiveEvent session
      case first of
        Left (RealtimeBadFrame _) -> pure ()
        other -> expectationFailure ("unexpected: " <> show other)
      case second of
        Right (ResponseDone "e2" _) -> pure ()
        other -> expectationFailure ("unexpected: " <> show other)
    it "A server error event keeps the session open" $ do
      let handler pc = do
            conn <- WS.acceptRequest pc
            WS.sendTextData conn ("{\"type\":\"error\",\"event_id\":\"e1\",\"error\":{\"type\":\"invalid_request_error\",\"code\":\"invalid_value\",\"message\":\"bad\"}}" :: LBS.ByteString)
            WS.sendTextData conn ("{\"type\":\"session.updated\",\"event_id\":\"e2\",\"session\":{}}" :: LBS.ByteString)
            void (try @SomeException (forever (WS.receiveDataMessage conn)))
      (first, second) <- withServer handler $ \endpoint ->
        fmap (either (error . show) id) . withRealtime endpoint "m" $ \session ->
          (,) <$> receiveEvent session <*> receiveEvent session
      case first of
        Right (ServerErrorEvent "e1" err) -> errorCode err `shouldBe` Just "invalid_value"
        other -> expectationFailure ("unexpected: " <> show other)
      case second of
        Right (SessionUpdated "e2" _) -> pure ()
        other -> expectationFailure ("unexpected: " <> show other)
  describe "sendEvent" $ do
    it "Concurrent sends do not interleave" $ do
      frames <- newEmptyMVar
      let handler pc = do
            conn <- WS.acceptRequest pc
            msgs <- replicateM 1000 (WS.receiveData conn)
            putMVar frames (msgs :: [LBS.ByteString])
      msgs <- withServer handler $ \endpoint -> do
        r <- withRealtime endpoint "m" $ \session -> do
          dones <- forM [1 .. 10 :: Int] $ \t -> do
            done <- newEmptyMVar
            _ <- forkIO $ do
              forM_ [1 .. 100 :: Int] $ \n ->
                sendEvent session (InputAudioBufferAppend Nothing (T.pack (show t <> "-" <> show n)))
                  >>= either (expectationFailure . show) pure
              putMVar done ()
            pure done
          mapM_ takeMVar dones
          takeMVar frames
        either (\f -> expectationFailure (show f) >> pure []) pure r
      length msgs `shouldBe` 1000
      forM_ msgs $ \m ->
        case decode m of
          Just (Object o) -> KM.lookup "type" o `shouldBe` Just (String "input_audio_buffer.append")
          _ -> expectationFailure ("not a JSON object: " <> show m)
  describe "voice-loop helpers" $ do
    it "Audio bytes survive the trip" $ do
      let handler pc = do
            conn <- WS.acceptRequest pc
            msg <- WS.receiveData conn
            case decode msg of
              Just (Object o) | Just (String audio) <- KM.lookup "audio" o ->
                WS.sendTextData conn . encode $
                  object
                    [ "type" .= ("response.output_audio.delta" :: T.Text)
                    , "event_id" .= ("e1" :: T.Text)
                    , "response_id" .= ("r1" :: T.Text)
                    , "item_id" .= ("i1" :: T.Text)
                    , "output_index" .= (0 :: Int)
                    , "content_index" .= (0 :: Int)
                    , "delta" .= audio
                    ]
              _ -> pure ()
            void (try @SomeException (forever (WS.receiveDataMessage conn)))
      r <- withServer handler $ \endpoint ->
        withRealtime endpoint "m" $ \session -> do
          sent <- appendAudio session (BS.pack [0, 1, 2, 255])
          (,) sent <$> receiveEvent session
      case r of
        Right (Right (), Right ev) -> audioDeltaBytes ev `shouldBe` Just (BS.pack [0, 1, 2, 255])
        other -> expectationFailure ("unexpected: " <> show other)
    it "A function call is answered in one piece" $ do
      frames <- newEmptyMVar
      let handler pc = do
            conn <- WS.acceptRequest pc
            msgs <- replicateM 240 (WS.receiveData conn)
            putMVar frames (msgs :: [LBS.ByteString])
      msgs <- withServer handler $ \endpoint -> do
        r <- withRealtime endpoint "m" $ \session -> do
          done <- newEmptyMVar
          _ <- forkIO $ do
            forM_ [1 .. 200 :: Int] $ \_ ->
              appendAudio session (BS.pack [1, 2, 3]) >>= either (expectationFailure . show) pure
            putMVar done ()
          forM_ [1 .. 20 :: Int] $ \_ ->
            answerFunctionCall session "c1" "14:05" >>= either (expectationFailure . show) pure
          takeMVar done
          takeMVar frames
        either (\f -> expectationFailure (show f) >> pure []) pure r
      let typeOf m = case decode m of
            Just (Object o) -> KM.lookup "type" o
            _ -> Nothing
          itemOf m = case decode m of
            Just (Object o) -> KM.lookup "item" o
            _ -> Nothing
          creates = filter ((== Just (String "conversation.item.create")) . typeOf) msgs
      length creates `shouldBe` 20
      forM_ (zip msgs (drop 1 msgs)) $ \(m, next) ->
        if typeOf m == Just (String "conversation.item.create")
          then do
            itemOf m
              `shouldBe` Just
                ( object
                    [ "type" .= ("function_call_output" :: T.Text)
                    , "call_id" .= ("c1" :: T.Text)
                    , "output" .= ("14:05" :: T.Text)
                    ]
                )
            typeOf next `shouldBe` Just (String "response.create")
          else pure ()
    it "audioDeltaBytes gives Nothing for a text delta" $
      audioDeltaBytes (OutputTextDelta "e" "r" "i" 0 0 "AAEC/w==") `shouldBe` Nothing
    it "audioDeltaBytes gives Nothing for base64 that does not decode" $
      audioDeltaBytes (OutputAudioDelta "e" "r" "i" 0 0 "not base64!") `shouldBe` Nothing
  where
    delta eid d =
      encode
        ( object
            [ "type" .= ("response.output_text.delta" :: T.Text)
            , "event_id" .= (eid :: T.Text)
            , "response_id" .= ("r1" :: T.Text)
            , "item_id" .= ("i1" :: T.Text)
            , "output_index" .= (0 :: Int)
            , "content_index" .= (0 :: Int)
            , "delta" .= (d :: T.Text)
            ]
        )
    responseDone = "{\"type\":\"response.done\",\"event_id\":\"e2\",\"response\":{}}" :: LBS.ByteString
    isLeft = either (const True) (const False)
