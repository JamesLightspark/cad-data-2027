-- | Database integration tests. They run only when CAD_TEST_DATABASE_URL is set
-- (a libpq connection string to a disposable database: the schema "cad" is dropped).
module CadData.DbSpec (spec) where

import CadData.Db (runDb, setupDb, withDb)
import CadData.Db.Conditioning (NarLatest (..), latestNar, unitBBox)
import CadData.Db.Nar (recordNarRun)
import CadData.Db.Registry (ImportSummary (..), importUnits, listUnits)
import CadData.Geo.BBox (BBox (..))
import CadData.Registry.Types (CsdCode (..), RegistryId (..), Unit (..))
import CadData.Source.Nar.Types (NarSummary (..), UnitStats (..))
import Data.ByteString.Char8 qualified as BC
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import Database.Persist.Sql (ConnectionPool, rawExecute, runSqlPool)
import System.Environment (lookupEnv)
import Test.Hspec (Spec, describe, expectationFailure, it, pendingWith, runIO, shouldBe)

unit :: Text -> Text -> [Text] -> Unit
unit rid nm cs = Unit{registryId = RegistryId{text = rid}, name = nm, prov = "ON", wave = "Done", csdCodes = [CsdCode{text = c} | c <- cs]}

t0 :: UTCTime
t0 = UTCTime (fromGregorian 2026 12 3) 0

stats :: Int -> UnitStats
stats n = UnitStats{addresses = n, residential = n - 1, noCoords = 1, locations = n `div` 2, residentialLocations = n `div` 3}

summary :: Text -> Int -> NarSummary
summary rel n =
    NarSummary
        { release = rel
        , perUnit = Map.fromList [(RegistryId{text = "R001"}, stats n), (RegistryId{text = "R002"}, stats (n * 2))]
        , perUnitBox = Map.fromList [(RegistryId{text = "R001"}, BBox{minLon = -79.6, minLat = 43.5, maxLon = -79.1, maxLat = 43.9})]
        , locationsKept = 0
        , addressRowsRead = 0
        }

-- | Fresh schema for each test.
withFresh :: String -> (ConnectionPool -> IO ()) -> IO ()
withFresh conn act = do
    r <- withDb (BC.pack conn) $ \pool -> do
        runSqlPool (rawExecute "SET LOCAL client_min_messages TO warning; DROP SCHEMA IF EXISTS cad CASCADE" []) pool
        _ <- setupDb pool
        act pool
    either (expectationFailure . show) pure r

spec :: Spec
spec = describe "CadData.Db (PostgreSQL)" $ do
    conn <- runIO (lookupEnv "CAD_TEST_DATABASE_URL")
    let dbIt label act = it label $ maybe (pendingWith "set CAD_TEST_DATABASE_URL to run") (`withFresh` act) conn
    dbIt "sets up idempotently" $ \pool -> do
        again <- setupDb pool
        again `shouldBe` []
    dbIt "imports units, updates them and replaces CSD lists" $ \pool -> do
        s1 <- runDb pool (importUnits t0 [unit "R002" "Toronto" ["3520005"], unit "R004" "Peel" ["3521005", "3521010"]])
        s1 `shouldBe` ImportSummary{inserted = 2, updated = 0, csds = 3}
        let changed = [unit "R002" "Toronto" ["3520005"], unit "R004" "Peel Region" ["3521024", "3521005"]]
        s2 <- runDb pool (importUnits t0 changed)
        s2 `shouldBe` ImportSummary{inserted = 0, updated = 2, csds = 3}
        listed <- runDb pool listUnits
        listed `shouldBe` changed
    dbIt "records NAR runs; the latest output per unit wins" $ \pool -> do
        missing <- runDb pool (recordNarRun t0 t0 "out" [unit "R001" "A" ["1"], unit "R002" "B" ["2"]] (summary "NAR_202512" 10))
        either id (const []) missing `shouldBe` ["R001", "R002"]
        _ <- runDb pool (importUnits t0 [unit "R001" "Alpha" ["1"], unit "R002" "Beta" ["2"]])
        r1 <- runDb pool (recordNarRun t0 t0 "out" [unit "R001" "Alpha" ["1"], unit "R002" "Beta" ["2"]] (summary "NAR_202512" 10))
        either (const False) (const True) r1 `shouldBe` True
        let later = addUTCTime 3600 t0
        _ <- runDb pool (recordNarRun later later "out" [unit "R001" "Alpha" ["1"], unit "R002" "Beta" ["2"]] (summary "NAR_202606" 20))
        rows <- runDb pool latestNar
        map (\r -> (r.registryId, r.release, r.addresses, r.noCoords)) rows
            `shouldBe` [("R001", "NAR_202606", 20, 1), ("R002", "NAR_202606", 40, 1)]
        box <- runDb pool (unitBBox "R001")
        box `shouldBe` Just BBox{minLon = -79.6, minLat = 43.5, maxLon = -79.1, maxLat = 43.9}
        none <- runDb pool (unitBBox "R002")
        none `shouldBe` Nothing
