module LLM.Chat.RealtimeEventSpec (spec) where

import Data.Aeson (Object, Result (..), Value (..), decode, encode, fromJSON, object, toJSON, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.Text (Text)
import Data.Text qualified as T
import LLM.Chat.Realtime.Event
import Test.Hspec
import Test.QuickCheck hiding (Success)

genText :: Gen Text
genText = T.pack <$> arbitrary

genObject :: Gen Object
genObject = do
  ks <- listOf (T.pack <$> listOf1 (elements ['a' .. 'z']))
  vs <- vectorOf (length ks) (String <$> genText)
  pure (KM.fromList (zip (map Key.fromText ks) vs))

genContent :: Gen UserContent
genContent =
  oneof
    [ InputText <$> genText
    , InputAudio <$> genText <*> liftArbitrary genText
    ]

genItem :: Gen ConversationItem
genItem =
  oneof
    [ UserMessage <$> listOf genContent
    , AssistantMessage <$> listOf genText
    , SystemMessage <$> listOf genText
    , FunctionCallOutput <$> genText <*> genText
    , OtherItem . KM.insert "type" (String "mcp_call") <$> genObject
    ]

genEvent :: Gen ClientEvent
genEvent = do
  eid <- liftArbitrary genText
  oneof
    [ SessionUpdate eid <$> genObject
    , InputAudioBufferAppend eid <$> genText
    , pure (InputAudioBufferCommit eid)
    , pure (InputAudioBufferClear eid)
    , pure (OutputAudioBufferClear eid)
    , ConversationItemCreate eid <$> liftArbitrary genText <*> genItem
    , ConversationItemRetrieve eid <$> genText
    , ConversationItemTruncate eid <$> genText <*> arbitrary <*> arbitrary
    , ConversationItemDelete eid <$> genText
    , ResponseCreate eid <$> liftArbitrary genObject
    , ResponseCancel eid <$> liftArbitrary genText
    ]

oneOfEach :: [(ClientEvent, Text)]
oneOfEach =
  [ (SessionUpdate Nothing KM.empty, "session.update")
  , (InputAudioBufferAppend Nothing "AAEC/w==", "input_audio_buffer.append")
  , (InputAudioBufferCommit Nothing, "input_audio_buffer.commit")
  , (InputAudioBufferClear Nothing, "input_audio_buffer.clear")
  , (OutputAudioBufferClear Nothing, "output_audio_buffer.clear")
  , (ConversationItemCreate Nothing Nothing (UserMessage [InputText "x"]), "conversation.item.create")
  , (ConversationItemRetrieve Nothing "i", "conversation.item.retrieve")
  , (ConversationItemTruncate Nothing "i" 0 100, "conversation.item.truncate")
  , (ConversationItemDelete Nothing "i", "conversation.item.delete")
  , (ResponseCreate Nothing Nothing, "response.create")
  , (ResponseCancel Nothing Nothing, "response.cancel")
  ]

typeField :: ClientEvent -> Maybe Value
typeField ev = case toJSON ev of
  Object o -> KM.lookup "type" o
  _ -> Nothing

genServerEvent :: Gen ServerEvent
genServerEvent = do
  e <- genText
  r <- genText
  i <- genText
  o <- arbitrary
  c <- arbitrary
  d <- genText
  obj <- genObject
  oneof
    [ pure (SessionCreated e obj)
    , pure (SessionUpdated e obj)
    , ServerErrorEvent e <$> (ServerError <$> genText <*> maybeOf genText <*> genText <*> maybeOf genText <*> maybeOf genText)
    , pure (SpeechStarted e o i)
    , pure (SpeechStopped e o i)
    , AudioBufferCommitted e i <$> maybeOf genText
    , pure (AudioBufferCleared e)
    , TranscriptionDelta e i <$> maybeOf arbitrary <*> maybeOf genText
    , pure (TranscriptionCompleted e i c d)
    , pure (ResponseCreated e obj)
    , pure (ResponseDone e obj)
    , pure (OutputAudioDelta e r i o c d)
    , pure (OutputAudioDone e r i o c)
    , pure (OutputAudioTranscriptDelta e r i o c d)
    , pure (OutputAudioTranscriptDone e r i o c d)
    , pure (OutputTextDelta e r i o c d)
    , pure (OutputTextDone e r i o c d)
    , pure (FunctionCallArgumentsDelta e r i o d d)
    , pure (FunctionCallArgumentsDone e r i o d i d)
    , RateLimitsUpdated e <$> listOf genObject
    , do
        suffix <- T.pack <$> listOf1 (elements ['a' .. 'z'])
        let ty = "x." <> suffix
        pure (ServerOther ty (KM.insert "type" (String ty) obj))
    ]
  where
    maybeOf g = oneof [pure Nothing, Just <$> g]

spec :: Spec
spec = describe "LLM.Chat.Realtime.Event" $ do
  describe "client events" $ do
    it "writes the type of each of the eleven events" $
      mapM_ (\(ev, ty) -> typeField ev `shouldBe` Just (String ty)) oneOfEach

    it "writes event_id only when present" $ do
      toJSON (InputAudioBufferCommit Nothing)
        `shouldBe` object ["type" .= ("input_audio_buffer.commit" :: Text)]
      toJSON (InputAudioBufferCommit (Just "e1"))
        `shouldBe` object ["type" .= ("input_audio_buffer.commit" :: Text), "event_id" .= ("e1" :: Text)]

    it "encodes a user text message" $
      toJSON (ConversationItemCreate Nothing Nothing (UserMessage [InputText "Bonjour"]))
        `shouldBe` object
          [ "type" .= ("conversation.item.create" :: Text)
          , "item"
              .= object
                [ "type" .= ("message" :: Text)
                , "role" .= ("user" :: Text)
                , "content" .= [object ["type" .= ("input_text" :: Text), "text" .= ("Bonjour" :: Text)]]
                ]
          ]

    it "encodes a function call output" $
      toJSON (FunctionCallOutput "c1" "14:05")
        `shouldBe` object
          [ "type" .= ("function_call_output" :: Text)
          , "call_id" .= ("c1" :: Text)
          , "output" .= ("14:05" :: Text)
          ]

    it "keeps any other item as it is" $ do
      let o = KM.fromList [("type", String "reasoning"), ("id", String "r1")]
      fromJSON (Object o) `shouldBe` Success (OtherItem o)

    it "round-trips every client event" $
      property $ forAll genEvent $ \ev -> fromJSON (toJSON ev) === Success ev

  describe "server events" $ do
    it "decodes a function call with its arguments" $
      decodeServerEvent
        "{\"type\":\"response.function_call_arguments.done\",\"event_id\":\"e1\",\"response_id\":\"r1\",\"item_id\":\"i1\",\"output_index\":0,\"call_id\":\"c1\",\"name\":\"get_time\",\"arguments\":\"{\\\"tz\\\":\\\"Europe/Paris\\\"}\"}"
        `shouldBe` Right (FunctionCallArgumentsDone "e1" "r1" "i1" 0 "c1" "get_time" "{\"tz\":\"Europe/Paris\"}")

    it "decodes a transcription" $
      decodeServerEvent
        "{\"type\":\"conversation.item.input_audio_transcription.completed\",\"event_id\":\"e2\",\"item_id\":\"i2\",\"content_index\":0,\"transcript\":\"Quelle heure est-il ?\"}"
        `shouldBe` Right (TranscriptionCompleted "e2" "i2" 0 "Quelle heure est-il ?")

    it "decodes the input audio buffer events" $ do
      decodeServerEvent "{\"type\":\"input_audio_buffer.speech_started\",\"event_id\":\"e\",\"audio_start_ms\":120,\"item_id\":\"i\"}"
        `shouldBe` Right (SpeechStarted "e" 120 "i")
      decodeServerEvent "{\"type\":\"input_audio_buffer.speech_stopped\",\"event_id\":\"e\",\"audio_end_ms\":900,\"item_id\":\"i\"}"
        `shouldBe` Right (SpeechStopped "e" 900 "i")
      decodeServerEvent "{\"type\":\"input_audio_buffer.committed\",\"event_id\":\"e\",\"item_id\":\"i\",\"previous_item_id\":\"p\"}"
        `shouldBe` Right (AudioBufferCommitted "e" "i" (Just "p"))
      decodeServerEvent "{\"type\":\"input_audio_buffer.committed\",\"event_id\":\"e\",\"item_id\":\"i\",\"previous_item_id\":null}"
        `shouldBe` Right (AudioBufferCommitted "e" "i" Nothing)
      decodeServerEvent "{\"type\":\"input_audio_buffer.committed\",\"event_id\":\"e\",\"item_id\":\"i\"}"
        `shouldBe` Right (AudioBufferCommitted "e" "i" Nothing)
      decodeServerEvent "{\"type\":\"input_audio_buffer.cleared\",\"event_id\":\"e\"}"
        `shouldBe` Right (AudioBufferCleared "e")

    it "decodes a transcription delta, whose delta is optional" $ do
      decodeServerEvent "{\"type\":\"conversation.item.input_audio_transcription.delta\",\"event_id\":\"e\",\"item_id\":\"i\",\"content_index\":1,\"delta\":\"Qu\"}"
        `shouldBe` Right (TranscriptionDelta "e" "i" (Just 1) (Just "Qu"))
      decodeServerEvent "{\"type\":\"conversation.item.input_audio_transcription.delta\",\"event_id\":\"e\",\"item_id\":\"i\",\"logprobs\":[]}"
        `shouldBe` Right (TranscriptionDelta "e" "i" Nothing Nothing)
      decodeServerEvent "{\"type\":\"conversation.item.input_audio_transcription.delta\",\"event_id\":\"e\",\"item_id\":\"i\",\"delta\":null}"
        `shouldBe` Right (TranscriptionDelta "e" "i" Nothing Nothing)

    it "decodes the response events" $ do
      let response = KM.fromList [("id", String "r1")]
      decodeServerEvent "{\"type\":\"response.created\",\"event_id\":\"e\",\"response\":{\"id\":\"r1\"}}"
        `shouldBe` Right (ResponseCreated "e" response)
      decodeServerEvent "{\"type\":\"response.output_audio.done\",\"event_id\":\"e\",\"response_id\":\"r\",\"item_id\":\"i\",\"output_index\":1,\"content_index\":2}"
        `shouldBe` Right (OutputAudioDone "e" "r" "i" 1 2)
      decodeServerEvent "{\"type\":\"response.output_audio_transcript.delta\",\"event_id\":\"e\",\"response_id\":\"r\",\"item_id\":\"i\",\"output_index\":1,\"content_index\":2,\"delta\":\"Bon\"}"
        `shouldBe` Right (OutputAudioTranscriptDelta "e" "r" "i" 1 2 "Bon")
      decodeServerEvent "{\"type\":\"response.output_audio_transcript.done\",\"event_id\":\"e\",\"response_id\":\"r\",\"item_id\":\"i\",\"output_index\":1,\"content_index\":2,\"transcript\":\"Bonjour\"}"
        `shouldBe` Right (OutputAudioTranscriptDone "e" "r" "i" 1 2 "Bonjour")
      decodeServerEvent "{\"type\":\"response.output_text.done\",\"event_id\":\"e\",\"response_id\":\"r\",\"item_id\":\"i\",\"output_index\":1,\"content_index\":2,\"text\":\"Bonjour\"}"
        `shouldBe` Right (OutputTextDone "e" "r" "i" 1 2 "Bonjour")
      decodeServerEvent "{\"type\":\"response.function_call_arguments.delta\",\"event_id\":\"e\",\"response_id\":\"r\",\"item_id\":\"i\",\"output_index\":0,\"call_id\":\"c\",\"delta\":\"{\\\"t\"}"
        `shouldBe` Right (FunctionCallArgumentsDelta "e" "r" "i" 0 "c" "{\"t")

    it "decodes the rate limits" $
      decodeServerEvent "{\"type\":\"rate_limits.updated\",\"event_id\":\"e\",\"rate_limits\":[{\"name\":\"requests\",\"limit\":100,\"remaining\":99,\"reset_seconds\":1.5}]}"
        `shouldSatisfy` \case
          Right (RateLimitsUpdated "e" [limit]) -> KM.lookup "name" limit == Just (String "requests")
          _ -> False

    it "keeps an unknown event whole" $
      decodeServerEvent "{\"type\":\"mcp_list_tools.completed\",\"event_id\":\"e9\",\"item_id\":\"i9\"}"
        `shouldBe` Right
          ( ServerOther
              "mcp_list_tools.completed"
              (KM.fromList [("type", String "mcp_list_tools.completed"), ("event_id", String "e9"), ("item_id", String "i9")])
          )

    it "decodes an error event" $
      decodeServerEvent "{\"type\":\"error\",\"event_id\":\"e3\",\"error\":{\"type\":\"invalid_request_error\",\"code\":\"invalid_value\",\"message\":\"bad\"}}"
        `shouldBe` Right (ServerErrorEvent "e3" (ServerError "invalid_request_error" (Just "invalid_value") "bad" Nothing Nothing))

    it "names the type of a known event with wrong fields" $
      case decodeServerEvent "{\"type\":\"response.output_audio.delta\",\"event_id\":\"e4\"}" of
        Left e -> e `shouldSatisfy` T.isInfixOf "response.output_audio.delta"
        Right ev -> expectationFailure (show ev)

    it "names response.output_audio.delta when only delta is missing" $
      case decodeServerEvent "{\"type\":\"response.output_audio.delta\",\"event_id\":\"e4\",\"response_id\":\"r1\",\"item_id\":\"i1\",\"output_index\":0,\"content_index\":0}" of
        Left e -> do
          e `shouldSatisfy` T.isInfixOf "response.output_audio.delta"
          e `shouldSatisfy` T.isInfixOf "delta"
        Right ev -> expectationFailure (show ev)

    it "keeps an unknown event that has no event_id" $
      decodeServerEvent "{\"type\":\"future.thing\"}"
        `shouldBe` Right (ServerOther "future.thing" (KM.fromList [("type", String "future.thing")]))

    it "refuses a frame that is not a JSON object" $
      decodeServerEvent "[1]" `shouldSatisfy` either (const True) (const False)

  describe "ToJSON ServerEvent" $ do
    it "Every server event survives an encoding and a decoding" $
      property $
        forAll genServerEvent $ \event -> decodeServerEvent (encode (toJSON event)) === Right event
    it "An unknown event is re-emitted unchanged" $ do
      let frame = "{\"type\":\"conversation.item.added\",\"event_id\":\"e7\",\"item\":{\"id\":\"i1\"}}"
      case decodeServerEvent frame of
        Right event@(ServerOther _ o) -> do
          toJSON event `shouldBe` Object o
          decode frame `shouldBe` Just (toJSON event)
        other -> expectationFailure (show other)

  describe "session configuration" $ do
    it "encodes server VAD and PCM audio, without instructions" $ do
      let cfg =
            defaultSessionConfig
              { sessionOutputModalities = Just ["audio"]
              , sessionVoice = Just "marin"
              , sessionInputFormat = Just AudioPcm
              , sessionOutputFormat = Just AudioPcm
              , sessionTurnDetection = Just (Just (ServerVad Nothing Nothing (Just 500)))
              }
          pcm = object ["type" .= ("audio/pcm" :: Text), "rate" .= (24000 :: Int)]
      toJSON cfg
        `shouldBe` object
          [ "type" .= ("realtime" :: Text)
          , "output_modalities" .= ["audio" :: Text]
          , "audio"
              .= object
                [ "input"
                    .= object
                      [ "format" .= pcm
                      , "turn_detection"
                          .= object ["type" .= ("server_vad" :: Text), "silence_duration_ms" .= (500 :: Int)]
                      ]
                , "output" .= object ["format" .= pcm, "voice" .= ("marin" :: Text)]
                ]
          ]
      KM.member "instructions" (sessionObject cfg) `shouldBe` False

    it "PCM at 16000 Hz is encoded" $ do
      let session = sessionObject defaultSessionConfig {sessionInputFormat = Just (AudioPcmAt 16000), sessionOutputFormat = Just (AudioPcmAt 24000)}
      toJSON session `shouldBe` object ["type" .= ("realtime" :: Text), "audio" .= object ["input" .= object ["format" .= object ["type" .= ("audio/pcm" :: Text), "rate" .= (16000 :: Int)]], "output" .= object ["format" .= object ["type" .= ("audio/pcm" :: Text), "rate" .= (24000 :: Int)]]]]

    it "The output token limit is encoded" $ do
      KM.lookup "max_output_tokens" (sessionObject defaultSessionConfig {sessionMaxOutputTokens = Just (MaxOutputTokens 200)}) `shouldBe` Just (Number 200)
      KM.lookup "max_output_tokens" (sessionObject defaultSessionConfig {sessionMaxOutputTokens = Just MaxOutputTokensInf}) `shouldBe` Just (String "inf")
      KM.member "max_output_tokens" (sessionObject defaultSessionConfig) `shouldBe` False

    it "writes only the type for the default configuration" $
      toJSON defaultSessionConfig `shouldBe` object ["type" .= ("realtime" :: Text)]

    it "writes no turn detection as null, distinct from unset" $ do
      let at c = KM.lookup "audio" (sessionObject c)
      at defaultSessionConfig `shouldBe` Nothing
      at defaultSessionConfig {sessionTurnDetection = Just Nothing}
        `shouldBe` Just (object ["input" .= object ["turn_detection" .= Null]])

    it "encodes tools and tool choice" $ do
      let cfg =
            defaultSessionConfig
              { sessionTools =
                  Just [FunctionTool "get_time" (Just "Time") (Just (object ["type" .= ("object" :: Text)]))]
              , sessionToolChoice = Just (ToolChoiceFunction "get_time")
              }
          o = sessionObject cfg
      KM.lookup "tool_choice" o
        `shouldBe` Just (object ["type" .= ("function" :: Text), "name" .= ("get_time" :: Text)])
      KM.lookup "tools" o
        `shouldBe` Just
          ( toJSON
              [ object
                  [ "type" .= ("function" :: Text)
                  , "name" .= ("get_time" :: Text)
                  , "description" .= ("Time" :: Text)
                  , "parameters" .= object ["type" .= ("object" :: Text)]
                  ]
              ]
          )

    it "lets the free object win over the typed fields" $ do
      let extra = KM.fromList [("max_output_tokens", Number 200), ("instructions", String "Be very brief")]
          o = sessionObject defaultSessionConfig {sessionInstructions = Just "Be brief", sessionExtra = extra}
      KM.lookup "max_output_tokens" o `shouldBe` Just (Number 200)
      KM.lookup "instructions" o `shouldBe` Just (String "Be very brief")
