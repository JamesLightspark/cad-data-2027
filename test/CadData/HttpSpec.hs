module CadData.HttpSpec (spec) where

import CadData.Http (CachedFile (..), HttpError (..), download, headStatus)
import CadData.MockServer (Hit (..), testHttp, withMock)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as B16
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.IORef (readIORef)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Network.HTTP.Types (status200, status206, status404, status503)
import Network.Wai (rawPathInfo, requestHeaders, requestMethod)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

payload :: BL.ByteString
payload = BL.pack (take 100000 (cycle [0 .. 250]))

spec :: Spec
spec = describe "CadData.Http" $ do
    -- /f.bin with Range support, /flaky (503 twice, then 200), 404 otherwise.
    let handler req _ seen = case rawPathInfo req of
            "/f.bin" -> case lookup "Range" (requestHeaders req) of
                Just r
                    | Just from <- BS.stripPrefix "bytes=" r
                    , Just (n, "-") <- BC.readInt from ->
                        (status206, [], BL.drop (fromIntegral n) payload)
                _ -> (status200, [], if requestMethod req == "HEAD" then "" else payload)
            "/flaky" -> if seen < 2 then (status503, [], "busy") else (status200, [], "ok")
            _ -> (status404, [], "")
        url port p = T.pack ("http://127.0.0.1:" <> show port <> p)
    it "downloads into the content-addressed cache, then serves it without a request" $
        withSystemTempDirectory "http" $ \dir -> withMock handler $ \port hits -> do
            h <- testHttp dir
            r1 <- download h (url port "/f.bin")
            r2 <- download h (url port "/f.bin")
            case (r1, r2) of
                (Right a, Right b) -> do
                    a.sha256 `shouldBe` decodeUtf8 (B16.encode (SHA256.hashlazy payload))
                    (a.fromCache, b.fromCache, b.path == a.path) `shouldBe` (False, True, True)
                    BL.readFile a.path >>= (`shouldBe` payload)
                other -> expectationFailure (show other)
            length <$> readIORef hits >>= (`shouldBe` 1)
    it "resumes a partial download with a Range request" $
        withSystemTempDirectory "http" $ \dir -> withMock handler $ \port hits -> do
            h <- testHttp dir
            let u = url port "/f.bin"
                key = BC.unpack (B16.encode (SHA256.hash (encodeUtf8 u)))
            createDirectoryIfMissing True (dir </> "partial")
            BL.writeFile (dir </> "partial" </> key <> ".part") (BL.take 40000 payload)
            r <- download h u
            either (expectationFailure . show) (\f -> BL.readFile f.path >>= (`shouldBe` payload)) r
            map (.hitRange) <$> readIORef hits >>= (`shouldBe` [Just "bytes=40000-"])
    it "retries transient failures" $
        withSystemTempDirectory "http" $ \dir -> withMock handler $ \port hits -> do
            h <- testHttp dir
            r <- download h (url port "/flaky")
            fmap (.size) r `shouldBe` Right 2
            length <$> readIORef hits >>= (`shouldBe` 3)
    it "does not retry a 404" $
        withSystemTempDirectory "http" $ \dir -> withMock handler $ \port hits -> do
            h <- testHttp dir
            r <- download h (url port "/missing")
            fmap (.size) r `shouldBe` Left (HttpStatus (url port "/missing") 404)
            length <$> readIORef hits >>= (`shouldBe` 1)
            headStatus h (url port "/missing") >>= (`shouldBe` Right 404)
