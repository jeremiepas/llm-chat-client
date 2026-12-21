# llm-chat-client

[![CI](https://github.com/jeremiepas/llm-chat-client/actions/workflows/ci.yml/badge.svg)](https://github.com/jeremiepas/llm-chat-client/actions/workflows/ci.yml)
[![Hackage](https://img.shields.io/hackage/v/llm-chat-client.svg)](https://hackage.haskell.org/package/llm-chat-client)
[![hackage.avionix](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fjeremiepas%2Fllm-chat-client%2Fbadges%2Fhackage-avionix.json)](https://hackage.avionix.space/package/llm-chat-client)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](LICENSE)

A client for OpenAI-compatible chat completion and embedding endpoints.

## Use it

Add the package to the `build-depends` of your cabal file:

```cabal
build-depends: llm-chat-client ^>=0.1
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

## Realtime

`LLM.Chat.Realtime` opens one WebSocket session per conversation with the Realtime API of an
OpenAI-compatible endpoint, and `LLM.Chat.Realtime.Event` holds the typed client and server events
and their JSON. The servers that serve `/v1/realtime` are OpenAI and a LiteLLM proxy in front of
it; llama.cpp and vLLM do not.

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
play = undefined -- your audio output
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
