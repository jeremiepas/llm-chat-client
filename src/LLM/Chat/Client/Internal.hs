-- | The transport shared by "LLM.Chat.Client" and "LLM.Chat.Router": the endpoint, the client, the
-- answer types, one JSON POST and the redaction of what an endpoint must not show. Not exposed.
module LLM.Chat.Client.Internal
  ( Endpoint (..)
  , defaultEndpoint
  , Client (..)
  , newClient
  , HttpAnswer (..)
  , EndpointFailure (..)
  , CallFailure (..)
  , callPromptTooLarge
  , postWith
  , CallBody (..)
  , callText
  , callBinary
  , withCallResponse
  , redact
  , endpointSecrets
  ) where

import Control.Exception (SomeAsyncException, SomeException, fromException, throwIO, try)
import Data.Aeson (eitherDecode)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.CaseInsensitive qualified as CI
import Data.List qualified as List
import Data.Char (isDigit)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8With, encodeUtf8)
import Data.Text.Encoding.Error (lenientDecode)
import LLM.Chat (Rejection (..), classifyRejection, errorMessage, scrubAddresses)
import Network.HTTP.Client
  ( HttpException (..)
  , HttpExceptionContent (..)
  , Manager
  , Request (..)
  , RequestBody (..)
  , Response (..)
  , brConsume
  , httpLbs
  , managerResponseTimeout
  , newManager
  , parseRequest
  , responseTimeoutMicro
  , withResponse
  )
import Network.HTTP.Client.MultipartFormData (Part, formDataBody)
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types (Method, hAuthorization, hContentType, hUserAgent, statusCode)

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

-- | Why a voice call failed.
data CallFailure
  = -- | The endpoint is not a URL, or nothing answered.
    CallEndpoint EndpointFailure
  | -- | The endpoint refused: the status, how 'LLM.Chat.classifyRejection' reads it, and its
    -- message with addresses and secrets removed.
    CallRefused Int Rejection Text
  | -- | The input does not fit the batch: the tokens it needs and the batch size, when the message
    -- gives them.
    CallPromptTooLarge (Maybe Int) (Maybe Int)
  | -- | The endpoint answered with a success that cannot be read.
    CallBadAnswer Text
  deriving stock (Eq, Show)

-- | Recognise the llama.cpp message for an input that exceeds the batch size (@too large to
-- process@, whatever the status) and read its two numbers: the tokens and the batch size. A
-- message without numbers gives @Just (Nothing, Nothing)@; any other message gives 'Nothing'.
callPromptTooLarge :: Text -> Maybe (Maybe Int, Maybe Int)
callPromptTooLarge message
  | "too large to process" `T.isInfixOf` message = Just (tokens, batch)
  | otherwise = Nothing
  where
    tokens = case T.breakOn " tokens)" message of
      (before, rest) | not (T.null rest) -> number (T.takeWhileEnd isDigit before)
      _ -> Nothing
    batch = case T.breakOn "batch size: " message of
      (_, rest) | not (T.null rest) -> number (T.takeWhile isDigit (T.drop 12 rest))
      _ -> Nothing
    number digits
      | T.null digits = Nothing
      | otherwise = Just (read (T.unpack digits))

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

-- | The body of a voice call.
data CallBody
  = -- | No body, for a @GET@.
    NoBody
  | -- | A JSON body.
    JsonBody LBS.ByteString
  | -- | A @multipart\/form-data@ body.
    FormBody [Part]

-- | Send one request and read a text answer: on success the body is redacted like every other
-- body of this library; on any other status the failure is typed and holds only redacted text.
callText ::
  Client -> (Text -> Text) -> Method -> CallBody -> IO (Either CallFailure HttpAnswer)
callText = callWith False

-- | Like 'callText', but a successful body is returned untouched, since audio must not be decoded
-- as text to be redacted. The text of a failure is still redacted.
callBinary ::
  Client -> (Text -> Text) -> Method -> CallBody -> IO (Either CallFailure HttpAnswer)
callBinary = callWith True

callWith ::
  Bool ->
  Client ->
  (Text -> Text) ->
  Method ->
  CallBody ->
  IO (Either CallFailure HttpAnswer)
callWith binary client pathOf verb body =
  buildRequest client pathOf verb body >>= \case
    Left failure -> pure (Left failure)
    Right request -> do
      answered <-
        try (try (httpLbs request (clientManager client)))
          :: IO (Either SomeException (Either HttpException (Response LBS.ByteString)))
      -- An exception thrown at this thread from outside goes on; any other one says nothing
      -- that may be shown.
      case answered of
        Left err | Just asynchronous <- fromException err -> throwIO (asynchronous :: SomeAsyncException)
        _ -> pure ()
      pure $ case answered of
        Left _ -> Left (CallEndpoint (EndpointDown "the request to the endpoint failed"))
        Right (Left err) ->
          Left (CallEndpoint (EndpointDown (describeFailure (endpointTimeoutSeconds endpoint) err)))
        Right (Right response) ->
          let status = statusCode (responseStatus response)
              headers =
                [ (T.toLower (lenient (CI.original header)), redact secrets (lenient value))
                | (header, value) <- responseHeaders response
                ]
              raw = responseBody response
           in if status >= 200 && status < 300
                then
                  Right
                    HttpAnswer
                      { answerStatus = status
                      , answerHeaders = headers
                      , answerBody =
                          if binary
                            then raw
                            else LBS.fromStrict (encodeUtf8 (redact secrets (lenient (LBS.toStrict raw))))
                      }
                else Left (refusal secrets status raw)
  where
    endpoint = clientEndpoint client
    secrets = endpointSecrets endpoint
    lenient = decodeUtf8With lenientDecode

-- | The request of a call, or why none can be made.
buildRequest :: Client -> (Text -> Text) -> Method -> CallBody -> IO (Either CallFailure Request)
buildRequest client pathOf verb body =
  case parseRequest (T.unpack (pathOf (endpointBaseUrl endpoint))) :: Maybe Request of
    Nothing -> pure (Left (CallEndpoint (EndpointNotConfigured "the endpoint address is not a URL")))
    Just base -> do
      let plain =
            base
              { method = verb
              , requestHeaders =
                  [(hUserAgent, "llm-chat-client")]
                    <> [(hContentType, "application/json") | JsonBody _ <- [body]]
                    <> [(CI.mk (encodeUtf8 name), encodeUtf8 value) | (name, value) <- endpointHeaders endpoint]
                    <> [(hAuthorization, "Bearer " <> encodeUtf8 key) | Just key <- [apiKey]]
              }
      Right <$> case body of
        NoBody -> pure plain
        JsonBody bytes -> pure plain {requestBody = RequestBodyLBS bytes}
        FormBody parts -> formDataBody parts plain
  where
    endpoint = clientEndpoint client
    apiKey = case endpointApiKey endpoint of
      Just key | not (T.null key) -> Just key
      _ -> Nothing

-- | Send a request and hand its answer to the action while the body is still unread: on a success
-- the redacted headers and a function that reads the next piece of the body (empty at the end), on
-- anything else the typed failure. The response is closed when the action ends, on every exit.
-- What the action throws goes on; what the connection throws is a failure given to the action.
withCallResponse :: forall a.
  Client ->
  (Text -> Text) ->
  Method ->
  CallBody ->
  (Either CallFailure ([(Text, Text)], IO BS.ByteString) -> IO a) ->
  IO a
withCallResponse client pathOf verb body act =
  buildRequest client pathOf verb body >>= \case
    Left failure -> act (Left failure)
    Right request -> do
      outcome <-
        try
          ( try
              ( withResponse request (clientManager client) $ \response -> do
                  let status = statusCode (responseStatus response)
                  if status >= 200 && status < 300
                    then
                      let headers =
                            [ (T.toLower (lenient (CI.original header)), redact secrets (lenient value))
                            | (header, value) <- responseHeaders response
                            ]
                       in try (act (Right (headers, responseBody response)))
                    else do
                      pieces <- brConsume (responseBody response)
                      try (act (Left (refusal secrets status (LBS.fromChunks pieces))))
              )
          )
          :: IO (Either SomeException (Either HttpException (Either SomeException a)))
      case outcome of
        Left err
          | Just asynchronous <- fromException err -> throwIO (asynchronous :: SomeAsyncException)
          | otherwise -> act (Left (CallEndpoint (EndpointDown "the request to the endpoint failed")))
        Right (Left err) ->
          act (Left (CallEndpoint (EndpointDown (describeFailure (endpointTimeoutSeconds endpoint) err))))
        Right (Right (Left raised)) -> throwIO raised
        Right (Right (Right result)) -> pure result
  where
    endpoint = clientEndpoint client
    secrets = endpointSecrets endpoint
    lenient = decodeUtf8With lenientDecode

-- | The typed failure of an answer that is not a success.
refusal :: [Text] -> Int -> LBS.ByteString -> CallFailure
refusal secrets status raw =
  case callPromptTooLarge message of
    Just (tokens, batch) -> CallPromptTooLarge tokens batch
    Nothing -> case classifyRejection status message of
      RejectedCredentials -> CallRefused status RejectedCredentials "the endpoint refused the credentials"
      rejection -> CallRefused status rejection message
  where
    text = redact secrets (decodeUtf8With lenientDecode (LBS.toStrict raw))
    message =
      scrubAddresses $
        case eitherDecode (LBS.fromStrict (encodeUtf8 text)) of
          Right value -> errorMessage value
          Left _ -> T.take 300 text
