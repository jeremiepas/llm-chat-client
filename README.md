# llm-chat-client

[![CI](https://github.com/jeremiepas/llm-chat-client/actions/workflows/ci.yml/badge.svg)](https://github.com/jeremiepas/llm-chat-client/actions/workflows/ci.yml)
[![Hackage](https://img.shields.io/hackage/v/llm-chat-client.svg)](https://hackage.haskell.org/package/llm-chat-client)
[![hackage.avionix](https://img.shields.io/endpoint?url=https%3A%2F%2Fgithub.com%2Fjeremiepas%2Fllm-chat-client%2Freleases%2Flatest%2Fdownload%2Fhackage-avionix.json)](https://hackage.avionix.space/package/llm-chat-client)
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
