-- | A content-addressed cache for embedding vectors.
--
-- Entries live under @\<cacheRoot\>\/embeddings\/\<key\>.json@, where the key
-- is the SHA-256 digest of the model, the document prefix, and the prepared
-- text that was actually submitted. A change of model, prefix or prepared
-- text therefore selects another entry. Writes are atomic, and an absent,
-- unreadable or corrupt entry is a cache miss rather than an error.
module LLM.Chat.Embedding.Cache
  ( embeddingCacheDir
  , cacheKey
  , loadVector
  , saveVector
  , embeddingSourceHash
  ) where

import Control.Exception (SomeException, bracketOnError, catch)
import Crypto.Hash (Digest, hash)
import Crypto.Hash.Algorithms (SHA256)
import Data.Aeson (Value (..), decode, encode, object, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V
import Data.Vector.Unboxed qualified as VU
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile, renameFile)
import System.FilePath ((</>), takeDirectory, takeFileName)
import System.IO (hClose, hFlush, openTempFile)

-- | The directory holding cache entries, under the given root.
embeddingCacheDir :: FilePath -> FilePath
embeddingCacheDir cacheRoot = cacheRoot </> "embeddings"

-- | A content-addressed key: the SHA-256 digest, in hexadecimal, of the
-- model, the document prefix and the prepared text.
cacheKey :: Text -> Text -> Text -> String
cacheKey model docPrefix preparedText =
  show (hash (TE.encodeUtf8 (model <> docPrefix <> preparedText)) :: Digest SHA256)

-- | Load the vector for a model, prefix and prepared text. An absent key, an
-- undecodable file, a missing @vector@ field, or a filesystem exception is a
-- miss and returns 'Nothing'.
loadVector :: FilePath -> Text -> Text -> Text -> IO (Maybe (VU.Vector Double))
loadVector cacheRoot model docPrefix preparedText = do
  let entry = embeddingCacheDir cacheRoot </> cacheKey model docPrefix preparedText ++ ".json"
  exists <- doesFileExist entry
  if not exists
    then pure Nothing
    else do
      readResult <- (Just <$> LBS.readFile entry) `catch` \(_ :: SomeException) -> pure Nothing
      pure $ case readResult >>= decode of
        Just (Object object') -> case KeyMap.lookup "vector" object' of
          Just (Array array) -> Just (VU.fromList [realToFrac n | Number n <- V.toList array])
          _ -> Nothing
        _ -> Nothing

-- | Save a vector for a model, prefix and prepared text. The write is
-- atomic, and a failing cache write is swallowed because the API vector is
-- already in hand.
saveVector :: FilePath -> Text -> Text -> Text -> VU.Vector Double -> IO ()
saveVector cacheRoot model docPrefix preparedText vector =
  ( do
      let entry = embeddingCacheDir cacheRoot </> cacheKey model docPrefix preparedText ++ ".json"
      writeAtomic entry (encode (object ["vector" .= VU.toList vector]))
  )
    `catch` \(_ :: SomeException) -> pure ()

-- | Write a lazy byte string through a temporary file in the same directory,
-- then rename it over the target so a reader never sees a partial entry.
writeAtomic :: FilePath -> LBS.ByteString -> IO ()
writeAtomic target content = do
  let directory = takeDirectory target
  createDirectoryIfMissing True directory
  bracketOnError
    (openTempFile directory (takeFileName target ++ ".tmp"))
    cleanup
    ( \(temporary, handle) -> do
        LBS.hPut handle content
        hFlush handle
        hClose handle
        renameFile temporary target
    )
  where
    cleanup (temporary, handle) = do
      hClose handle `catch` \(_ :: SomeException) -> pure ()
      removeFile temporary `catch` \(_ :: SomeException) -> pure ()

-- | The persisted source hash for an embedding record: the same digest as
-- 'cacheKey', as text. Two records that prepare to the same text under the
-- same model and prefix carry the same hash.
embeddingSourceHash :: Text -> Text -> Text -> Text
embeddingSourceHash model docPrefix preparedText =
  T.pack (cacheKey model docPrefix preparedText)
