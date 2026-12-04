module CadData.Source.Nar.ReleaseSpec (spec) where

import CadData.MockServer (testHttp, withMock)
import CadData.Source.Nar.Release (FetchedRelease (..), candidateReleases, fetchLatestNar, findLatestRelease)
import Data.ByteString.Lazy qualified as BL
import Data.Text qualified as T
import Data.Time (fromGregorian)
import Network.HTTP.Types (status200, status404)
import Network.Wai (rawPathInfo, requestMethod)
import System.Directory (pathIsSymbolicLink)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

spec :: Spec
spec = describe "CadData.Source.Nar.Release" $ do
    it "lists candidate months newest first, across a year boundary" $
        candidateReleases (fromGregorian 2026 2 15) 4 `shouldBe` ["202602", "202601", "202512", "202511"]
    let handler req _ _ = case rawPathInfo req of
            "/nar/202606.zip" -> (status200, [], if requestMethod req == "HEAD" then "" else "zipbytes")
            _ -> (status404, [], "")
    it "finds the newest published release and links it as raw/NAR_<YYYYMM>.zip" $
        withSystemTempDirectory "rel" $ \dir -> withMock handler $ \port _ -> do
            h <- testHttp (dir </> "cache")
            let base = T.pack ("http://127.0.0.1:" <> show port <> "/nar/")
                cands = candidateReleases (fromGregorian 2026 12 3) 12
            findLatestRelease h base cands >>= (`shouldBe` Right (Just "202606"))
            r <- fetchLatestNar h base cands (dir </> "out")
            case r of
                Left e -> expectationFailure (show e)
                Right f -> do
                    (f.release, f.zipLink) `shouldBe` ("NAR_202606", dir </> "out" </> "raw" </> "NAR_202606.zip")
                    pathIsSymbolicLink f.zipLink >>= (`shouldBe` True)
                    BL.readFile f.zipLink >>= (`shouldBe` "zipbytes")
    it "reports no release when none of the candidates exists" $
        withSystemTempDirectory "rel" $ \dir -> withMock handler $ \port _ -> do
            h <- testHttp dir
            findLatestRelease h (T.pack ("http://127.0.0.1:" <> show port <> "/nar/")) ["202612", "202611"] >>= (`shouldBe` Right Nothing)
