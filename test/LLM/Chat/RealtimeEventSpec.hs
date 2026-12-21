module LLM.Chat.RealtimeEventSpec (spec) where

import Data.Aeson (Object, Result (..), Value (..), fromJSON, object, toJSON, (.=))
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
