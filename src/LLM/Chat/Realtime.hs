-- | A Realtime session: one WebSocket connection per conversation with an
-- OpenAI-compatible Realtime endpoint.
module LLM.Chat.Realtime
  ( -- * Session URL
    realtimeUrl
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.HTTP.Types.URI (urlEncode)

-- | The WebSocket URL of a session, from the address of an endpoint and a
-- model name. The scheme @http@ becomes @ws@ and @https@ becomes @wss@; @ws@
-- and @wss@ are kept. The path is @\/v1\/realtime@, without @\/v1@ twice, and
-- the model is the percent-encoded query parameter @model@. Any other scheme,
-- or an address that is not a URL, gives @Left@ with a reason that does not
-- repeat the address.
realtimeUrl :: Text -> Text -> Either Text Text
realtimeUrl address model =
  case T.breakOn "://" (T.strip address) of
    (_, "") -> Left "the base URL is not a URL"
    (scheme, rest) -> do
      wsScheme <- mapScheme (T.toLower scheme)
      let remainder = T.drop 3 rest
      if T.null (T.dropWhile (== '/') remainder)
        then Left "the base URL has no host"
        else Right (wsScheme <> "://" <> realtimePath remainder <> "?model=" <> encode model)
  where
    encode = TE.decodeUtf8 . urlEncode True . TE.encodeUtf8

mapScheme :: Text -> Either Text Text
mapScheme scheme = case scheme of
  "http" -> Right "ws"
  "https" -> Right "wss"
  "ws" -> Right "ws"
  "wss" -> Right "wss"
  _ -> Left "the base URL scheme is not http, https, ws or wss"

realtimePath :: Text -> Text
realtimePath remainder
  | "/v1" `T.isSuffixOf` base = base <> "/realtime"
  | otherwise = base <> "/v1/realtime"
  where
    base = T.dropWhileEnd (== '/') remainder
