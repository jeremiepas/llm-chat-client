module LLM.Chat.EmbeddingCacheSpec (spec) where

import Control.Exception (finally)
import Data.ByteString.Lazy qualified as BSL
import Data.Char (isHexDigit)
import Data.Text qualified as T
import Data.Vector.Unboxed qualified as VU
import LLM.Chat.Embedding.Cache
import System.Directory
  ( createDirectory
  , getTemporaryDirectory
  , removeDirectoryRecursive
  , removeFile
  )
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import Test.Hspec

spec :: Spec
spec = do
  describe "EmbeddingCache" $ do
    it "round-trips a saved vector" $
      withTempDir $ \directory -> do
        saveVector directory "nomic-embed-text" "" "hello world" (VU.fromList [1.5, -2.0, 0.0])
        vector <- loadVector directory "nomic-embed-text" "" "hello world"
        vector `shouldBe` Just (VU.fromList [1.5, -2.0, 0.0 :: Double])

    it "treats an undecodable file as a miss" $
      withTempDir $ \directory -> do
        saveVector directory "m" "" "t" (VU.singleton 1.0)
        BSL.writeFile (embeddingCacheDir directory </> cacheKey "m" "" "t" ++ ".json") "{corrupt"
        vector <- loadVector directory "m" "" "t"
        vector `shouldBe` Nothing

    it "misses when the model changes" $
      withTempDir $ \directory -> do
        saveVector directory "model-a" "" "same text" (VU.singleton 1.0)
        other <- loadVector directory "model-b" "" "same text"
        other `shouldBe` Nothing
        same <- loadVector directory "model-a" "" "same text"
        same `shouldBe` Just (VU.singleton 1.0)

    it "misses when the document prefix changes" $
      withTempDir $ \directory -> do
        saveVector directory "m" "" "same text" (VU.singleton 1.0)
        other <- loadVector directory "m" "document: " "same text"
        other `shouldBe` Nothing
        same <- loadVector directory "m" "" "same text"
        same `shouldBe` Just (VU.singleton 1.0)

    it "returns Nothing for an absent key" $
      withTempDir $ \directory -> do
        vector <- loadVector directory "no-model" "" "no text" :: IO (Maybe (VU.Vector Double))
        vector `shouldBe` Nothing

    it "is a 64-character hexadecimal key" $
      let key = cacheKey "m" "" "t"
       in do
            length key `shouldBe` 64
            T.all isHexDigit (T.pack key) `shouldBe` True

    it "derives distinct keys from distinct texts, prefixes and models" $ do
      cacheKey "m" "" "t1" `shouldNotBe` cacheKey "m" "" "t2"
      cacheKey "m1" "" "t" `shouldNotBe` cacheKey "m2" "" "t"
      cacheKey "m" "" "t" `shouldNotBe` cacheKey "m" "p" "t"
      cacheKey "m" "" "t" `shouldNotBe` "t"
      cacheKey "m" "" "t" `shouldNotBe` "m"
      embeddingSourceHash "m" "" "t" `shouldBe` T.pack (cacheKey "m" "" "t")

withTempDir :: (FilePath -> IO a) -> IO a
withTempDir action = do
  root <- getTemporaryDirectory
  (path, handle) <- openTempFile root "llm-chat-client-cache"
  hClose handle
  removeFile path
  createDirectory path
  action path `finally` removeDirectoryRecursive path
