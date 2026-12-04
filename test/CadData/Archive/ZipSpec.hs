module CadData.Archive.ZipSpec (spec) where

import CadData.Archive.Zip (ZipEntry (..), readCentralDirectory, withEntryContents)
import CadData.TestZip (TestEntry (..), writeTestZip)
import Control.Exception (evaluate)
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BLC
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

spec :: Spec
spec = describe "CadData.Archive.Zip" $
    it "lists entries and streams stored and deflated contents" $
        withSystemTempDirectory "zip" $ \dir -> do
            let path = dir </> "t.zip"
                big = BLC.unlines [BLC.pack ("row," <> show i) | i <- [1 :: Int .. 200000]]
            writeTestZip
                path
                [ TestEntry{name = "a/stored.txt", body = "hello", deflate = False}
                , TestEntry{name = "b/big.csv", body = big, deflate = True}
                ]
            r <- readCentralDirectory path
            case r of
                Left err -> expectationFailure (show err)
                Right es -> do
                    map (.path) es `shouldBe` ["a/stored.txt", "b/big.csv"]
                    map (.method) es `shouldBe` [0, 8]
                    a <- traverse (\e -> withEntryContents path e (evaluate . BL.toStrict)) es
                    a `shouldBe` [Right "hello", Right (BL.toStrict big)]
