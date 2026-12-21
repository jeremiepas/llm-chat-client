-- | The HTTP transport for "LLM.Chat" and "LLM.Chat.Embedding".
--
-- A 'Client' owns one connection manager and one 'Endpoint'. Requests are
-- sent only to that endpoint. Response headers and bodies are searched for
-- the API key and for the parts of the endpoint address and those values are
-- replaced before they are returned. A connection failure is described by
-- its kind, never by the text of the exception, which can name the host.
--
-- An 'Endpoint' is also what the Realtime client (@LLM.Chat.Realtime@) opens
-- a WebSocket session on: it derives the @ws@ or @wss@ address from the same
-- base address, sends the same key and extra headers, and gives a failure
-- that holds neither the key nor the host.
module LLM.Chat.Client
  ( -- * Endpoints
    Endpoint (..)
  , defaultEndpoint
  , Client
  , newClient
  , chatCompletionsUrl
  , embeddingsUrl
    -- * One request
  , HttpAnswer (..)
  , EndpointFailure (..)
  , postChat
  , postEmbeddings
    -- * Parsed requests
  , chatCompletion
  , createEmbeddings
    -- * Redaction
  , redact
  , endpointSecrets
  ) where

import Control.Exception (SomeAsyncException, SomeException, fromException, throwIO, try)
import Data.Aeson (eitherDecode)
import Data.ByteString.Lazy qualified as LBS
import Data.CaseInsensitive qualified as CI
import Data.List qualified as List
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8With, encodeUtf8)
import Data.Text.Encoding.Error (lenientDecode)
import LLM.Chat (ModelRequest, Reply, errorMessage, parseReply, scrubAddresses)
import LLM.Chat qualified as Chat
import LLM.Chat.Embedding
  ( EmbeddingReply
  , EmbeddingRequest (..)
  , embeddingRequestBody
  , parseEmbeddingReply
  )
import Network.HTTP.Client
  ( HttpException (..)
  , HttpExceptionContent (..)
  , Manager
  , Request (..)
  , RequestBody (..)
  , Response (..)
  , httpLbs
  , managerResponseTimeout
  , newManager
  , parseRequest
  , responseTimeoutMicro
  )
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types (hAuthorization, hContentType, hUserAgent, statusCode)

-- | Where requests go and how they are authenticated.
data Endpoint
  = -- | An endpoint value, usually built with 'defaultEndpoint'.
    MkEndpoint
      { endpointBaseUrl :: Text
        -- ^ Base address, for example @https:\/\/api.example.org\/v1@. A
        -- trailing slash is ignored.
      , endpointApiKey :: Maybe Text
        -- ^ Bearer token, when the endpoint needs one.
      , endpointHeaders :: [(Text, Text)]
        -- ^ Extra request headers. Headers whose names look like credentials
        -- are redacted from answers as well.
      , endpointTimeoutSeconds :: Int
        -- ^ How long one request may take, in seconds.
      }
  deriving stock (Eq, Show)

-- | An endpoint with no key, no extra headers, and a timeout of 600 seconds.
defaultEndpoint :: Text -> Endpoint
defaultEndpoint url = MkEndpoint url Nothing [] 600

-- | A connection manager and the endpoint it sends to.
data Client = MkClient
  { clientManager :: Manager
  , clientEndpoint :: Endpoint
  }

-- | Create a client for an endpoint. The connection manager is reused by
-- every request made with the client.
newClient :: Endpoint -> IO Client
newClient endpoint = do
  manager <-
    newManager
      tlsManagerSettings
        { managerResponseTimeout =
            responseTimeoutMicro (max 1 (endpointTimeoutSeconds endpoint) * 1000000)
        }
  pure MkClient {clientManager = manager, clientEndpoint = endpoint}

-- | Where a chat completion is asked for, from the address of an endpoint.
-- An address that already ends with @\/v1@ is not given it twice. The
-- Realtime client follows the same rule for @\/v1\/realtime@.
chatCompletionsUrl :: Text -> Text
chatCompletionsUrl address = joinPath "chat/completions" address

-- | Where embeddings are asked for, from the address of an endpoint. An
-- address that already ends with @\/v1@ is not given it twice.
embeddingsUrl :: Text -> Text
embeddingsUrl address = joinPath "embeddings" address

joinPath :: Text -> Text -> Text
joinPath suffix address
  | "/v1" `T.isSuffixOf` base = base <> "/" <> suffix
  | otherwise = base <> "/v1/" <> suffix
  where
    base = T.dropWhileEnd (== '/') (T.strip address)

-- | What an endpoint answered: the status, the headers (names in lower case)
-- and the body. The key and the address parts have been redacted.
data HttpAnswer = HttpAnswer
  { answerStatus :: Int
  -- ^ The HTTP status.
  , answerHeaders :: [(Text, Text)]
  -- ^ Response headers with lower-case names.
  , answerBody :: LBS.ByteString
  -- ^ The response body.
  }
  deriving stock (Eq, Show)

-- | Why an endpoint did not answer.
data EndpointFailure
  = -- | The endpoint cannot be used and no request was sent: its address is
    -- not a URL. The text never holds the address.
    EndpointNotConfigured Text
  | -- | Nothing answered: the connection failed, timed out, or was closed.
    -- The text says which and holds no address.
    EndpointDown Text
  deriving stock (Eq, Show)

-- | Send one chat completion body and return the raw answer.
postChat :: Client -> LBS.ByteString -> IO (Either EndpointFailure HttpAnswer)
postChat client body = postWith chatCompletionsUrl client body

-- | Send one embedding body and return the raw answer.
postEmbeddings :: Client -> LBS.ByteString -> IO (Either EndpointFailure HttpAnswer)
postEmbeddings client body = postWith embeddingsUrl client body

-- | Send a request and read a chat completion from the answer.
chatCompletion :: Client -> ModelRequest -> IO (Either Text Reply)
chatCompletion client request = do
  result <- postChat client (Chat.requestBody request)
  pure $ case result of
    Left failure -> Left (failureText failure)
    Right answer -> readChatAnswer answer

-- | Send an embedding request and read its vectors and usage from the answer.
createEmbeddings :: Client -> EmbeddingRequest -> IO (Either Text EmbeddingReply)
createEmbeddings client request = do
  result <- postEmbeddings client (embeddingRequestBody request)
  pure $ case result of
    Left failure -> Left (failureText failure)
    Right answer -> readEmbeddingAnswer (length (embeddingInput request)) answer

readChatAnswer :: HttpAnswer -> Either Text Reply
readChatAnswer answer
  | isSuccess (answerStatus answer) =
      case eitherDecode (answerBody answer) of
        Left reason -> Left ("the response is not valid JSON: " <> T.pack reason)
        Right value -> parseReply value
  | otherwise = Left (statusMessage answer)

readEmbeddingAnswer :: Int -> HttpAnswer -> Either Text EmbeddingReply
readEmbeddingAnswer count answer
  | isSuccess (answerStatus answer) =
      case eitherDecode (answerBody answer) of
        Left reason -> Left ("the response is not valid JSON: " <> T.pack reason)
        Right value -> parseEmbeddingReply count value
  | otherwise = Left (statusMessage answer)

statusMessage :: HttpAnswer -> Text
statusMessage answer =
  case eitherDecode (answerBody answer) of
    Right value ->
      let message = scrubAddresses (errorMessage value)
       in prefix <> if T.null message then "" else ": " <> message
    Left _ -> prefix
  where
    prefix = "the endpoint answered with status " <> T.pack (show (answerStatus answer))

failureText :: EndpointFailure -> Text
failureText = \case
  EndpointNotConfigured reason -> reason
  EndpointDown reason -> reason

isSuccess :: Int -> Bool
isSuccess status = status >= 200 && status < 300

postWith ::
  (Text -> Text) ->
  Client ->
  LBS.ByteString ->
  IO (Either EndpointFailure HttpAnswer)
postWith pathOf client body =
  case parseRequest (T.unpack (pathOf (endpointBaseUrl endpoint))) :: Maybe Request of
    Nothing -> pure (Left (EndpointNotConfigured "the endpoint address is not a URL"))
    Just base -> do
      let request =
            base
              { method = "POST"
              , requestBody = RequestBodyLBS body
              , requestHeaders =
                  [(hContentType, "application/json"), (hUserAgent, "llm-chat-client")]
                    <> customHeaders
                    <> [(hAuthorization, "Bearer " <> encodeUtf8 key) | Just key <- [apiKey]]
              }
          secrets = endpointSecrets endpoint
      answered <-
        try (try (httpLbs request (clientManager client)))
          :: IO (Either SomeException (Either HttpException (Response LBS.ByteString)))
      case answered of
        -- An exception thrown at this thread from outside is not a failure
        -- of the endpoint: it goes on. Anything else raised while the
        -- request was out says nothing that may be shown.
        Left err -> case fromException err of
          Just asynchronous -> throwIO (asynchronous :: SomeAsyncException)
          Nothing -> pure (Left (EndpointDown "the request to the endpoint failed"))
        Right (Left err) ->
          pure (Left (EndpointDown (describeFailure (endpointTimeoutSeconds endpoint) err)))
        Right (Right response) ->
          pure
            ( Right
                HttpAnswer
                  { answerStatus = statusCode (responseStatus response)
                  , answerHeaders =
                      [ (T.toLower (lenient (CI.original header)), redact secrets (lenient value))
                      | (header, value) <- responseHeaders response
                      ]
                  , answerBody =
                      LBS.fromStrict (encodeUtf8 (redact secrets (lenient (LBS.toStrict (responseBody response)))))
                  }
            )
  where
    endpoint = clientEndpoint client
    apiKey = case endpointApiKey endpoint of
      Just key | not (T.null key) -> Just key
      _ -> Nothing
    customHeaders =
      [ (CI.mk (encodeUtf8 name), encodeUtf8 value)
      | (name, value) <- endpointHeaders endpoint
      ]
    lenient = decodeUtf8With lenientDecode

-- | What of an endpoint must not be read in anything shown: its API key (when not empty), the
-- values of its extra headers named @authorization@, @proxy-authorization@, @x-api-key@ or
-- @api-key@, and the parts of its address (the address, its authority and its host, those of four
-- characters or more). The HTTP client and the Realtime client both redact with this list.
endpointSecrets :: Endpoint -> [Text]
endpointSecrets endpoint = keySecrets <> addressParts (endpointBaseUrl endpoint)
  where
    keySecrets =
      [key | Just key <- [endpointApiKey endpoint], not (T.null key)]
        <> [ value
           | (name, value) <- endpointHeaders endpoint
           , T.toLower name `elem` ["authorization", "proxy-authorization", "x-api-key", "api-key"]
           , not (T.null value)
           ]

-- | What of an address must not be read anywhere: the address as written,
-- without its last slashes, its authority, and its host. Longest first, so
-- that a part is never left behind by the replacement of another.
addressParts :: Text -> [Text]
addressParts address =
  [part | part <- [T.strip address, T.dropWhileEnd (== '/') (T.strip address), authority, host], T.length part >= 4]
  where
    afterScheme =
      let (_, rest) = T.breakOn "://" address
       in if T.null rest then address else T.drop 3 rest
    authority = T.takeWhile (`notElem` ['/', '?', '#']) afterScheme
    host = T.takeWhile (/= ':') (T.takeWhileEnd (/= '@') authority)

-- | A text with every occurrence of these values replaced by
-- @\<redacted\>@.
redact :: [Text] -> Text -> Text
redact secrets text = List.foldl' (\current secret -> T.replace secret "<redacted>" current) text secrets

-- | Why nothing answered, by its kind. The text of an exception names the
-- host it was sent to, so it is never shown.
describeFailure :: Int -> HttpException -> Text
describeFailure timeoutSeconds = \case
  InvalidUrlException _ _ -> "the address of the endpoint is not a URL"
  HttpExceptionRequest _ content -> case content of
    ConnectionFailure _ -> "the connection to the endpoint failed"
    ConnectionTimeout -> "the connection to the endpoint timed out"
    ResponseTimeout ->
      "the endpoint did not answer within " <> T.pack (show timeoutSeconds) <> " seconds"
    ConnectionClosed -> "the endpoint closed the connection before it answered"
    NoResponseDataReceived -> "the endpoint closed the connection before it answered"
    IncompleteHeaders -> "the endpoint closed the connection in the middle of its answer"
    ResponseBodyTooShort _ _ -> "the endpoint closed the connection in the middle of its answer"
    InvalidChunkHeaders -> "the endpoint closed the connection in the middle of its answer"
    TlsNotSupported -> "the secure connection to the endpoint could not be made"
    InternalException _ -> "the connection to the endpoint failed"
    ProxyConnectException _ _ _ -> "the proxy in front of the endpoint refused the connection"
    _ -> "the request to the endpoint failed"
