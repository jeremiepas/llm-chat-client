module Main (main) where

import qualified LLM.Chat.ClientSpec as ClientSpec
import qualified LLM.Chat.EmbeddingCacheSpec as EmbeddingCacheSpec
import qualified LLM.Chat.EmbeddingSpec as EmbeddingSpec
import qualified LLM.Chat.RealtimeEventSpec as RealtimeEventSpec
import qualified LLM.Chat.RealtimeExtraSpec as RealtimeExtraSpec
import qualified LLM.Chat.RealtimeSpec as RealtimeSpec
import qualified LLM.Chat.RejectionSpec as RejectionSpec
import qualified LLM.Chat.ReplySpec as ReplySpec
import qualified LLM.Chat.RequestSpec as RequestSpec
import qualified LLM.Chat.StreamSpec as StreamSpec
import qualified LLM.Chat.TokensSpec as TokensSpec
import qualified LLM.Chat.DecisionSpec as DecisionSpec
import qualified LLM.Chat.RouterSpec as RouterSpec
import qualified LLM.Chat.SpeechSpec as SpeechSpec
import qualified LLM.Chat.TranscriptionSpec as TranscriptionSpec
import qualified LLM.Chat.VoiceCallSpec as VoiceCallSpec
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
  RequestSpec.spec
  StreamSpec.spec
  ReplySpec.spec
  RejectionSpec.spec
  TokensSpec.spec
  EmbeddingSpec.spec
  ClientSpec.spec
  EmbeddingCacheSpec.spec
  RealtimeEventSpec.spec
  RealtimeSpec.spec
  DecisionSpec.spec
  RouterSpec.spec
  SpeechSpec.spec
  TranscriptionSpec.spec
  VoiceCallSpec.spec
  RealtimeExtraSpec.spec
