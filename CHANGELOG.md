# Changelog

All notable changes to `llm-chat-client` are listed here. Versions follow the
[Package Versioning Policy](https://pvp.haskell.org): `A.B.C.D`, where `A.B` changes when the API
breaks, `C` when something is added and `D` for a fix.

## Unreleased

## 0.2.1.0 — 2026-12-29

- Added `streamChatCompletion`: a streamed chat completion that hands each `Delta` (content, reasoning, tool call fragments, finish reason, usage) to a callback, can be stopped by the callback (`StopReading`), and returns the assembled `Reply` as `Streamed`. It takes the `RequestOptions` of `requestBodyWith`. Non-streaming bodies are unchanged.
- Added `LLM.Chat.Stream`: the Server-Sent-Events framing (`feedSse`, `finishSse`) and the folding of chunks into a `Reply` (`readFrame`, `applyFrame`, `streamReply`), as pure functions; and `streamingRequestBody` in `LLM.Chat`.

- Added `OrderedJSON` and `orderedSchema`: a tool schema (`toolDefParameters`) or a response schema built with them is written with its keys in the declared order.
- Added `RequestOptions`, `defaultRequestOptions`, `ToolChoice` and `requestBodyWith`, and `chatCompletionWith` in `LLM.Chat.Client`: `tool_choice` (`auto`, `none`, `required`, one named function) and `parallel_tool_calls` are settings. The defaults (`required`, `false`) are what `requestBody` and `chatCompletion` always wrote.
- Added `ResponseFormat`: a request can carry `response_format` as `json_object` or as `json_schema` with a name, a `strict` flag and a schema.
- Added `fetchServerProps` and `ServerProps` (with `parseServerProps`), to ask a llama.cpp server which voices its speech model offers (`GET /props`).
- No existing type changed: code written against 0.2.0.0 compiles unchanged and writes the same bytes.

## 0.2.0.0 — 2026-12-21

- Added a decision client: `LLM.Chat.Decision` and `decide`, for the llama.cpp `POST /v1/systemone` endpoint.
- Added a speech client: `LLM.Chat.Speech`, `synthesizeSpeech`, `withSpeechStream` and `streamSpeech`, for `POST /tts`.
- Added a transcription client: `LLM.Chat.Transcription` and `transcribe`, for `POST /v1/audio/transcriptions`.
- Added a router client: `LLM.Chat.Router` with `listRouterModels`, `loadRouterModel` and `unloadRouterModel`.
- Added the sample helpers `SampleFormat`, `sampleFormatFromContentType`, `stripWavHeader` and `float32ToPcm16`.
- Added the typed failure `CallFailure` and `callPromptTooLarge`, and the addresses `systemoneUrl`,
  `transcriptionsUrl`, `rootUrl`, `ttsUrl` and `routerUrl`.
- Realtime: added the PCM rate (`AudioPcmAt`), `ResponseConfig` with `requestResponseWith`, a `ToJSON`
  instance for `ServerEvent`, `receiveRawFrame` and `sendRawEvent`, an `openRealtime` that gives up
  after `endpointTimeoutSeconds`, and a `closeRealtime` that cannot hang on a stuck send.
- `reasoning_effort` now passes through `Sampling` when thinking is on (thinking off still writes `none`).
- `classifyRejection` reads a llama.cpp batch-size message (`too large to process`) as a size rejection.
- Changed `AudioFormat`: it has a new constructor `AudioPcmAt Int`. If you match on `AudioFormat`
  exhaustively, add a case for it.
- Changed `SessionConfig`: it has a new field `sessionMaxOutputTokens`. If you build it by position
  rather than with `defaultSessionConfig` and record syntax, add `Nothing`.

## 0.1.0.0

- First version: chat completion and embedding requests over `http-client`, with request and reply
  types, sampling presets, the model that answered, token usage, size estimates, and a
  content-addressed embedding cache.
- A client for the Realtime API is added: one WebSocket session per conversation with typed client
  and server events, the session configuration, and voice-loop helpers.
