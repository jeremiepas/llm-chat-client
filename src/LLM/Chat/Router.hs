-- | Model management of a llama.cpp router: list its models, load one, unload one.
--
-- Only a llama.cpp server started as a router serves these routes (@GET \/models@,
-- @POST \/models\/load@ and @POST \/models\/unload@, at the root of the server, from the tree that
-- also serves @\/v1\/systemone@). An OpenAI-compatible server does not, and a LiteLLM proxy does
-- not pass them: on either, the calls give 'LLM.Chat.Client.CallRefused' or a failure to read the
-- answer. The base address of the 'LLM.Chat.Client.Endpoint' may end with @\/v1@; it is dropped.
--
-- The facts here are read from the llama.cpp server of build b12129.
--
-- The readers are pure; the calls use the same client, key, headers and redaction as the other
-- calls of this library.
module LLM.Chat.Router
  ( ModelStatus (..)
  , RouterModel (..)
  , parseRouterModels
  , listRouterModels
  , loadRouterModel
  , unloadRouterModel
  ) where

import Data.Aeson (Value (..), eitherDecode, object, (.=))
import Data.Aeson qualified as A
import Data.Aeson.KeyMap qualified as KM
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import LLM.Chat.Client.Internal
  ( CallBody (..)
  , CallFailure (..)
  , Client
  , HttpAnswer (..)
  , callText
  )
import LLM.Chat.Client (routerUrl)

-- | The state of a model of the router.
data ModelStatus
  = -- | Not loaded.
    StatusUnloaded
  | -- | Being loaded.
    StatusLoading
  | -- | Loaded.
    StatusLoaded
  | -- | Loaded and asleep.
    StatusSleeping
  | -- | Being downloaded.
    StatusDownloading
  | -- | Any other status, as the router wrote it.
    StatusOther Text
  deriving stock (Eq, Show)

-- | One model of the router.
data RouterModel = RouterModel
  { routerModelId :: Text
  -- ^ The model name.
  , routerModelStatus :: Maybe ModelStatus
  -- ^ Its status, or 'Nothing' when the router gives none.
  , routerModelFailed :: Bool
  -- ^ Whether the last load failed.
  , routerModelExitCode :: Maybe Int
  -- ^ The exit code of the last failed load, when given.
  }
  deriving stock (Eq, Show)

-- | Read the answer of @GET \/models@: one entry per element of @data@.
parseRouterModels :: Value -> Either Text [RouterModel]
parseRouterModels = \case
  Object top | Just (Array items) <- KM.lookup "data" top -> traverse entry (V.toList items)
  _ -> Left "the router answer has no data array"
  where
    entry = \case
      Object item | Just (String name) <- KM.lookup "id" item -> Right (model name (KM.lookup "status" item))
      _ -> Left "a model of the router answer has no id"
    model name = \case
      Just (Object status) ->
        RouterModel
          { routerModelId = name
          , routerModelStatus = case KM.lookup "value" status of
              Just (String value) -> Just (statusOf value)
              _ -> Nothing
          , routerModelFailed = KM.lookup "failed" status == Just (Bool True)
          , routerModelExitCode = case KM.lookup "exit_code" status of
              Just (Number n) -> toBoundedInteger n
              _ -> Nothing
          }
      _ -> RouterModel name Nothing False Nothing
    statusOf = \case
      "unloaded" -> StatusUnloaded
      "loading" -> StatusLoading
      "loaded" -> StatusLoaded
      "sleeping" -> StatusSleeping
      "downloading" -> StatusDownloading
      other -> StatusOther other

-- | List the models of the router (@GET \/models@, at the root of the server).
listRouterModels :: Client -> IO (Either CallFailure [RouterModel])
listRouterModels client = do
  result <- callText client (routerUrl "") "GET" NoBody
  pure $ do
    answer <- result
    value <- either (\reason -> Left (CallBadAnswer ("the response is not valid JSON: " <> T.pack reason))) Right (eitherDecode (answerBody answer))
    either (Left . CallBadAnswer) Right (parseRouterModels value)

-- | Ask the router to load a model (@POST \/models\/load@). It succeeds only on a success status
-- with @\"success\": true@.
loadRouterModel :: Client -> Text -> IO (Either CallFailure ())
loadRouterModel client = postModel client "load"

-- | Ask the router to unload a model (@POST \/models\/unload@). It succeeds only on a success status
-- with @\"success\": true@.
unloadRouterModel :: Client -> Text -> IO (Either CallFailure ())
unloadRouterModel client = postModel client "unload"

postModel :: Client -> Text -> Text -> IO (Either CallFailure ())
postModel client action name = do
  result <- callText client (routerUrl action) "POST" (JsonBody (A.encode (object ["model" .= name])))
  pure $ do
    answer <- result
    case eitherDecode (answerBody answer) of
      Right (Object top) | KM.lookup "success" top == Just (Bool True) -> Right ()
      Right _ -> Left (CallBadAnswer "the router did not report success")
      Left reason -> Left (CallBadAnswer ("the response is not valid JSON: " <> T.pack reason))
