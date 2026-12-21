-- | Model management of a llama.cpp router: list its models, load one, unload one.
--
-- This module has no IO in its readers. The calls are in this module too, over the same
-- 'LLM.Chat.Client.Client' as the other calls.
module LLM.Chat.Router
  ( ModelStatus (..)
  , RouterModel (..)
  , parseRouterModels
  ) where

import Data.Aeson (Value (..))
import Data.Aeson.KeyMap qualified as KM
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)
import Data.Vector qualified as V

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
