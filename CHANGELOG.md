# Changelog

All notable changes to `llm-chat-client` are listed here. Versions follow the
[Package Versioning Policy](https://pvp.haskell.org): `A.B.C.D`, where `A.B` changes when the API
breaks, `C` when something is added and `D` for a fix.

## Unreleased

- First version: chat completion and embedding requests over `http-client`, with request and reply
  types, sampling presets, the model that answered, token usage, size estimates, and a
  content-addressed embedding cache.
- A client for the Realtime API is added: one WebSocket session per conversation with typed client
  and server events, the session configuration, and voice-loop helpers.
