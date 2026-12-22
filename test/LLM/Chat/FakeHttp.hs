-- | A loopback HTTP\/1.1 server for tests: it serves one canned exchange on @127.0.0.1@ at a port
-- the system chooses, and hands the request it received to the test.
module LLM.Chat.FakeHttp
  ( Received (..)
  , Reply (..)
  , Chunk (..)
  , Body (..)
  , jsonReply
  , withFakeHttp
  ) where

import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, readMVar, takeMVar)
import Control.Exception (SomeException, bracket, finally, try)
import Control.Monad (void)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Char (toLower)
import Data.Text qualified as T
import LLM.Chat.Client (Endpoint, defaultEndpoint)
import Network.Socket qualified as N
import Network.Socket.ByteString (recv, sendAll)
import Numeric (showHex)

-- | The request the server received. Header names are in lower case.
data Received = Received
  { receivedMethod :: ByteString
  , receivedPath :: ByteString
  , receivedHeaders :: [(ByteString, ByteString)]
  , receivedBody :: ByteString
  }
  deriving stock (Eq, Show)

-- | One piece of a chunked answer.
data Chunk
  = -- | Send these bytes as one chunk.
    Chunk ByteString
  | -- | Wait until this variable is filled before the next piece.
    WaitFor (MVar ())
  | -- | Wait until the client closes the connection, then fill this variable.
    UntilClosed (MVar ())

-- | The body of an answer.
data Body
  = -- | One body with a @Content-Length@.
    Whole ByteString
  | -- | A chunked body, piece by piece.
    Chunked [Chunk]

-- | The canned answer.
data Reply = Reply
  { replyStatus :: Int
  , replyHeaders :: [(ByteString, ByteString)]
  , replyBody :: Body
  }

-- | A 200 answer holding one JSON body.
jsonReply :: ByteString -> Reply
jsonReply body = Reply 200 [("Content-Type", "application/json")] (Whole body)

-- | Serve one exchange; the action gets an endpoint that points at the server and a function that
-- waits for the received request.
withFakeHttp :: Reply -> (Endpoint -> IO Received -> IO a) -> IO a
withFakeHttp reply act = bracket open N.close $ \sock -> do
  port <- N.socketPort sock
  received <- newEmptyMVar
  tid <- forkIO . void . try @SomeException $ do
    (conn, _) <- N.accept sock
    ( do
        request <- readRequest conn
        putMVar received request
        answer conn reply
      )
      `finally` N.close conn
  act (defaultEndpoint ("http://127.0.0.1:" <> T.pack (show port))) (readMVar received)
    `finally` killThread tid
  where
    open = do
      sock <- N.socket N.AF_INET N.Stream N.defaultProtocol
      N.bind sock (N.SockAddrInet 0 (N.tupleToHostAddress (127, 0, 0, 1)))
      N.listen sock 1
      pure sock

readRequest :: N.Socket -> IO Received
readRequest conn = do
  (headBytes, rest) <- readHead BS.empty
  let (requestLine, headerLines) = case BC.lines (BC.filter (/= '\r') headBytes) of
        [] -> (mempty, [])
        first : others -> (first, others)
      (verb, afterVerb) = BC.break (== ' ') requestLine
      path = BC.takeWhile (/= ' ') (BC.drop 1 afterVerb)
      headers =
        [ (BC.map toLower name, BC.dropWhile (== ' ') (BS.drop 1 value))
        | line <- headerLines
        , not (BS.null line)
        , let (name, value) = BC.break (== ':') line
        ]
      wanted = maybe 0 (maybe 0 fst . BC.readInt) (lookup "content-length" headers)
  body <- readBody wanted rest
  pure (Received verb path headers body)
  where
    readHead acc = case BS.breakSubstring "\r\n\r\n" acc of
      (h, r) | not (BS.null r) -> pure (h, BS.drop 4 r)
      _ -> do
        more <- recv conn 4096
        if BS.null more then pure (acc, BS.empty) else readHead (acc <> more)
    readBody wanted acc
      | BS.length acc >= wanted = pure (BS.take wanted acc)
      | otherwise = do
          more <- recv conn 4096
          if BS.null more then pure acc else readBody wanted (acc <> more)

answer :: N.Socket -> Reply -> IO ()
answer conn reply = do
  sendAll conn $
    "HTTP/1.1 " <> BC.pack (show (replyStatus reply)) <> " Fake\r\nConnection: close\r\n"
      <> BS.concat [name <> ": " <> value <> "\r\n" | (name, value) <- replyHeaders reply]
      <> case replyBody reply of
        Whole body -> "Content-Length: " <> BC.pack (show (BS.length body)) <> "\r\n\r\n" <> body
        Chunked _ -> "Transfer-Encoding: chunked\r\n\r\n"
  case replyBody reply of
    Whole _ -> pure ()
    Chunked chunks -> do
      mapM_ send chunks
      sendAll conn "0\r\n\r\n"
  where
    send = \case
      Chunk bytes ->
        sendAll conn (BC.pack (showHex (BS.length bytes) "") <> "\r\n" <> bytes <> "\r\n")
      WaitFor gate -> takeMVar gate
      UntilClosed seen ->
        let drain = do
              more <- try @SomeException (recv conn 1)
              case more of
                Right bytes | not (BS.null bytes) -> drain
                _ -> putMVar seen ()
         in drain
