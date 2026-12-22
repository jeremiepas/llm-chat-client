# llm-chat-client

[![CI](https://github.com/jeremiepas/llm-chat-client/actions/workflows/ci.yml/badge.svg)](https://github.com/jeremiepas/llm-chat-client/actions/workflows/ci.yml)
[![Hackage](https://img.shields.io/hackage/v/llm-chat-client.svg)](https://hackage.haskell.org/package/llm-chat-client)
[![hackage.avionix](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fjeremiepas%2Fllm-chat-client%2Fbadges%2Fhackage-avionix.json)](https://hackage.avionix.space/package/llm-chat-client)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](LICENSE)

A client for OpenAI-compatible chat completion and embedding endpoints.

## Use it

Add the package to the `build-depends` of your cabal file:

```cabal
build-depends: llm-chat-client ^>=0.2
```

## Example

```haskell
{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import LLM.Chat
import LLM.Chat.Client

main :: IO ()
main = do
  client <- newClient (defaultEndpoint "https://api.example.org/v1")
  let request =
        ModelRequest
          { requestModel = "llama3.2"
          , requestMessages = [SystemMessage "Be concise.", UserMessage "Hello!"]
          , requestTools = []
          , requestSampling = mempty
          , requestThinking = True
          , requestMaxTokens = 256
          , requestNoFallback = False
          }
  result <- chatCompletion client request
  case result of
    Left problem -> print problem
    Right reply -> print (replyModel reply, replyContent reply)
```

## Tools, tool choice and response format

Three request settings live in `RequestOptions`; `requestBody` and `chatCompletion` use
`defaultRequestOptions` (a tool is required, tool calls are not parallel, no response format), and
`requestBodyWith` and `chatCompletionWith` take your own.

```haskell
{-# LANGUAGE OverloadedStrings #-}
import Data.Aeson (object, (.=))
import LLM.Chat
import LLM.Chat.Client

-- 1. A schema written with `orderedSchema` keeps the order of its properties in the bytes sent.
finish :: ToolDef
finish =
  ToolDef "finish" "End the turn." . orderedSchema $
    OrderedObject
      [ ("type", OrderedValue "object")
      , ( "properties"
        , OrderedObject
            [ ("summary", OrderedValue (object ["type" .= ("string" :: String)]))
            , ("confidence", OrderedValue (object ["type" .= ("number" :: String)]))
            ]
        )
      ]

-- 2. tool_choice (ToolChoiceAuto, ToolChoiceNone, ToolChoiceRequired, ToolChoiceFunction "name")
--    and parallel_tool_calls. 3. response_format, as json_object or as a json_schema.
options :: RequestOptions
options =
  defaultRequestOptions
    { optionsToolChoice = ToolChoiceAuto
    , optionsParallelToolCalls = True
    , optionsResponseFormat =
        Just (ResponseJsonSchema "answer" True (orderedSchema (OrderedValue (object ["type" .= ("object" :: String)]))))
    }

-- body = requestBodyWith options request; or: chatCompletionWith options client request
```

Tool choice and parallel calls are written only when the request has tools.

## Streaming

`streamChatCompletion` asks for a streamed completion (`"stream": true` with
`stream_options.include_usage`), calls your function with every `Delta` as it arrives, and returns
the assembled `Reply` when the stream ends. The first call is the time to the first token; answering
`StopReading` closes the response and returns what was read, with `streamedStopped` true.

```haskell
{-# LANGUAGE OverloadedStrings #-}
import Data.IORef
import Data.Text qualified as T
import Data.Time.Clock (diffUTCTime, getCurrentTime)  -- from the time package
import LLM.Chat
import LLM.Chat.Client
import LLM.Chat.Stream

streamed :: Client -> ModelRequest -> IO ()
streamed client request = do
  started <- getCurrentTime
  first <- newIORef True
  result <- streamChatCompletion defaultRequestOptions client request $ \delta -> do
    isFirst <- atomicModifyIORef' first (\f -> (False, f))
    now <- getCurrentTime
    if isFirst then putStrLn ("first token after " <> show (diffUTCTime now started)) else pure ()
    case delta of
      ContentDelta text -> putStr (T.unpack text)
      _ -> pure ()
    -- stop a generation that has run for too long
    pure (if diffUTCTime now started > 30 then StopReading else KeepReading)
  case result of
    Left failure -> print failure
    Right answer -> print (replyUsage (streamedReply answer), streamedStopped answer)
```

Failures are `CallFailure`: a refused request before any delta is `CallRefused`; an error object in the
stream, an event that is not JSON, or a body that ends with neither `[DONE]` nor a finish reason is
`CallBadAnswer` or `CallEndpoint`; a server that ignores `stream` and answers plain JSON is read like
`chatCompletion`. An exception of your function propagates after the response is closed. A read that
gets nothing for `endpointTimeoutSeconds` is a failure; to give up on silence sooner, wrap the call in
`System.Timeout.timeout`. The framing and the folding are pure functions in `LLM.Chat.Stream`
(`feedSse`, `readFrame`, `streamReply`) if you read a stream yourself.

## Realtime

`LLM.Chat.Realtime` opens one WebSocket session per conversation with the Realtime API of an
OpenAI-compatible endpoint, and `LLM.Chat.Realtime.Event` holds the typed client and server events
and their JSON. The servers that serve `/v1/realtime` are OpenAI, a LiteLLM proxy in front of it,
and llama.cpp from build b12129; vLLM does not. llama.cpp takes PCM16 at 16000 Hz in and gives
PCM16 at 24000 Hz out (read the rates from `session.created`), has no server turn detection, and
accepts only session update, append, commit, clear, item create (user text and function output),
response create and cancel.

The session address comes from the `Endpoint`, the way the chat completions address does: the path
`/v1/realtime` under the base URL (never `/v1` twice), `http` becoming `ws` and `https` becoming
`wss`, and the model as the `model` query parameter. A base URL that is already `ws` or `wss` is
kept; any other scheme is refused with `RealtimeNotConfigured` before a connection is attempted.
The handshake carries `Authorization: Bearer <key>` when the endpoint has a key, and the extra
headers of the endpoint. It sends no `OpenAI-Beta` header.

A voice loop opens a session, configures it with a `SessionConfig` (PCM audio at 24000 Hz and
server VAD here, with `sessionObject` giving the `session` of `session.update`), appends microphone audio, plays the audio deltas, and answers function calls:

```haskell
{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Concurrent (forkIO)
import Control.Monad (void)
import Data.ByteString (ByteString)
import LLM.Chat.Client
import LLM.Chat.Realtime
import LLM.Chat.Realtime.Event

main :: IO ()
main = do
  let endpoint = (defaultEndpoint "https://api.example.org") {endpointApiKey = Just "sk-..."}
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

-- Send what the microphone records, in chunks of raw PCM bytes, until the session is closed.
microphone :: Session -> IO ()
microphone session = do
  chunk <- readChunk
  sent <- appendAudio session chunk
  either (const (pure ())) (const (microphone session)) sent

-- Play the audio the model speaks and answer its function calls, until the session fails.
speaker :: Session -> IO ()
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
readChunk = undefined -- your audio capture

play :: ByteString -> IO ()
play _ _ = pure () -- your audio output
```

`sendEvent` can be called from several threads at once and never interleaves the frames of two
events; `answerFunctionCall` sends the `function_call_output` item and `response.create` with no
other event between them. `withRealtime` closes the session on every exit of its body, an
exception included, and `closeRealtime` can be called more than once.

Failures are values: `openRealtime`, `sendEvent` and `receiveEvent` return a `RealtimeFailure`
(`RealtimeNotConfigured`, `RealtimeRefused` with the HTTP status, `RealtimeClosed` with the close
code and reason, `RealtimeBadFrame`, and a failure of the transport). No failure text holds the API
key or the host. A `RealtimeBadFrame` leaves the session usable for the next frame, and a server
`error` event is a typed server event, not a failure.

A server event whose `type` the library does not model is returned as `ServerOther` with its type
and the whole JSON object. In the same way, a field of the session that `SessionConfig` does not
model can be set with its free JSON object, which is merged last at the top level of `session` and
wins over the typed fields.

## Voice endpoints

`LLM.Chat.Decision`, `LLM.Chat.Speech`, `LLM.Chat.Transcription` and `LLM.Chat.Router` hold the
requests and replies of the llama.cpp server's decision, speech, transcription and router
endpoints; `decide`, `synthesizeSpeech`, `withSpeechStream`, `streamSpeech` and `transcribe` in
`LLM.Chat.Client` send them. Their addresses come from the `Endpoint`: `/v1/systemone` and
`/v1/audio/transcriptions` under the base URL (never `/v1` twice), and `/tts`, `/models`,
`/models/load` and `/models/unload` at the root of the server (the base URL without a trailing
`/v1`). The key is sent as `Authorization: Bearer`, with the extra headers of the endpoint.

Every call returns a `CallFailure` value, never an exception (an asynchronous exception excepted):
an `EndpointFailure` (the address is not a URL, nothing answered), `CallRefused` with the status,
the `Rejection` of `classifyRejection` and the message of the body, `CallBadAnswer` for a success
body that cannot be read, and `CallPromptTooLarge` with the token count and the batch size when
the server says the input is too large to process for its batch size. No failure text holds the API
key or the parts of the address. Audio bytes are returned unchanged.

A LiteLLM proxy passes decisions without files and transcription with `response_format=json`; it
does not pass `/tts`, decision files or router management. Router management is served by a
llama.cpp router only.

```haskell
{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import qualified Data.ByteString as BS
import LLM.Chat.Client
import LLM.Chat.Decision
import LLM.Chat.Router
import LLM.Chat.Speech
import LLM.Chat.Transcription

main :: IO ()
main = do
  client <- newClient (defaultEndpoint "http://127.0.0.1:8080/v1")

  -- A decision: one question, a probability for each option.
  decided <-
    decide client $
      DecisionRequest
        "d1"
        (StateText "User said: hello")
        []
        [("route", Question "Which action?" (ChoiceOf [("answer_directly", Just "Small talk"), ("stop_task", Nothing)]))]
  either print (print . decisionAnswers) decided

  -- Speech, streamed: each chunk holds whole samples, in the format the server announced.
  streamed <- streamSpeech client (defaultSpeechRequest "audio" "Bonjour") $ \format chunk ->
    play format (float32ToPcm16 chunk)
  either print pure streamed

  -- A transcription of a WAV file.
  audio <- BS.readFile "a.wav"
  heard <- transcribe client (defaultTranscriptionRequest "audio" audio)
  either print print heard

  -- The models of a llama.cpp router.
  models <- listRouterModels client
  either print (mapM_ print) models

play :: SampleFormat -> BS.ByteString -> IO ()
play _ _ = pure () -- your audio output
```

A decision is a `DecisionRequest`: a model, a state (`StateText`, `StateJson` or `StateNull`), optional
files (build a data URL with `dataUrl`) and one `Question` per id, each a `choice`, a `score` or a
`noul`. `decide` returns a `DecisionReply` with one typed `Answer` per question: the chosen option,
the probability of every option and the confidence for a `choice`; the expected level, the legend,
the probability of every level and the confidence for a `score`; the probability of true for a
`noul`; and the usage. `parseDecisionReply` reads a reply body given the request it answers, and
gives a `Left` that names what is missing.

A speech reply carries its `SampleFormat` (encoding, rate, channels), read from the
`Content-Type` or the WAV header and never assumed. `withSpeechStream` gives a stream whose format
is known before the first read and whose chunks are delivered as they arrive; `stripWavHeader` and
`float32ToPcm16` are the pure helpers. `listRouterModels`, `loadRouterModel` and
`unloadRouterModel` manage the models of a llama.cpp router.
`fetchServerProps client (Just "model")` reads `GET /props` and gives the `serverVoices` of a speech
model (empty when it has none); it does not load the model.

## Build and test

The compiler and cabal are pinned with [devenv](https://devenv.sh):

```bash
devenv shell -- lib-ci      # build, tests, cabal check, docs, and a build from the source tarball
devenv shell -- lib-test    # the tests only
```

Without devenv, a GHC listed in `tested-with` and `cabal test` are enough.

## Versions and releases

Versions follow the [Package Versioning Policy](https://pvp.haskell.org). Each release is a tag
`v<version>`, a GitHub release with the source tarball, and the same tarball on
[Hackage](https://hackage.haskell.org/package/llm-chat-client). See [CHANGELOG.md](CHANGELOG.md).

## Contributing

Issues and pull requests are welcome: see [CONTRIBUTING.md](CONTRIBUTING.md). To report a
vulnerability, see [SECURITY.md](SECURITY.md).

## License

[MIT](LICENSE)
