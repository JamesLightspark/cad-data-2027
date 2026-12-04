module CadData.Source.Nar.CompareSpec (spec) where

import CadData.Registry.Types (CsdCode (..), RegistryId (..), Unit (..))
import CadData.Source.Nar.Compare (CompareReport (..), UnitCompare (..), compareOutputs, renderReport)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldBe)

u1 :: Unit
u1 = Unit{registryId = RegistryId{text = "R001"}, name = "Alpha", prov = "ON", wave = "Done", csdCodes = [CsdCode{text = "3520005"}]}

writeOut :: FilePath -> BS.ByteString -> BS.ByteString -> IO ()
writeOut dir stats rows = do
    createDirectoryIfMissing True (dir </> "units" </> "R001_Alpha")
    BS.writeFile (dir </> "nar_stats.json") stats
    BS.writeFile (dir </> "units" </> "R001_Alpha" </> "addresses_nar.csv") ("ADDR_GUID,LOC_GUID,BG_LATITUDE,BG_LONGITUDE\r\n" <> rows)

statsA, statsNoCoords :: BS.ByteString
statsA = "{\"release\":\"NAR_X\",\"stats\":{\"R001\":{\"addresses\":2,\"residential\":1,\"no_coords\":0,\"locations\":2,\"residential_locations\":1}}}"
-- The prototype omits no_coords when it is zero.
statsNoCoords = "{\"stats\":{\"R001\":{\"addresses\":2,\"residential\":1,\"locations\":2,\"residential_locations\":1}}}"

spec :: Spec
spec = describe "CadData.Source.Nar.Compare" $ do
    it "passes identical outputs (coordinates within tolerance, missing no_coords as 0)" $
        withSystemTempDirectory "cmp" $ \dir -> do
            writeOut (dir </> "a") statsA "a1,l1,43.1000000,-79.1\r\na2,l2,43.2,-79.2\r\n"
            writeOut (dir </> "b") statsNoCoords "a2,l2,43.2,-79.2\r\na1,l1,43.1000004,-79.1\r\n"
            rep <- compareOutputs 1e-6 (dir </> "a") (dir </> "b") [u1]
            snd (renderReport rep) `shouldBe` True
    it "fails on a different ADDR_GUID set and a coordinate outside tolerance" $
        withSystemTempDirectory "cmp" $ \dir -> do
            writeOut (dir </> "a") statsA "a1,l1,43.1,-79.1\r\na3,l2,43.2,-79.2\r\n"
            writeOut (dir </> "b") statsA "a1,l1,43.11,-79.1\r\na2,l2,43.2,-79.2\r\n"
            rep <- compareOutputs 1e-6 (dir </> "a") (dir </> "b") [u1]
            map (\u -> (u.onlyOurs, u.onlyTheirs, u.coordMismatches)) rep.units `shouldBe` [(1, 1, 1)]
            snd (renderReport rep) `shouldBe` False
    it "reports a missing unit file as a problem" $
        withSystemTempDirectory "cmp" $ \dir -> do
            writeOut (dir </> "a") statsA "a1,l1,43.1,-79.1\r\n"
            createDirectoryIfMissing True (dir </> "b")
            BS.writeFile (dir </> "b" </> "nar_stats.json") (BC.pack "{}")
            rep <- compareOutputs 1e-6 (dir </> "a") (dir </> "b") [u1]
            (length rep.problems, snd (renderReport rep)) `shouldBe` (2, False)
