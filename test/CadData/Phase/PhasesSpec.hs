module CadData.Phase.PhasesSpec (spec) where

import CadData.Commands (Env (..), StepKind (..), StepRequest (..), runStep, stepRequest)
import CadData.Geo.Lambert (GeoPoint (..), LambertPoint (..), fromStatCanLambert)
import CadData.Phase.Address (LocationSummary (..), locationStats)
import CadData.Phase.Audit (AuditStats (..), GatherPlan (..), fsaOf, planGather, runGather)
import CadData.Phase.Building (MatchConfig (..), MatchStats (..), matchUnit)
import CadData.Phase.Lidar (Block (..), BlockPlan (..), blockAreaKm2, coveringBlock, generateBlocks)
import CadData.Registry.Types (CsdCode (..), RegistryId (..), Unit (..))
import CadData.Source.Nar.Row (csvRecords)
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BLC
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Hedgehog (assert, forAll)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)
import Text.Printf (printf)

unit :: Unit
unit = Unit{registryId = RegistryId{text = "R002"}, name = "Toronto", prov = "ON", wave = "Done", csdCodes = [CsdCode{text = "3520005"}]}

-- | Lambert (metres) to "lat,lon" text, so fixtures can be laid out in metres.
ll :: Double -> Double -> (String, String)
ll x y = case fromStatCanLambert LambertPoint{x, y} of
    Right g -> (printf "%.9f" g.lat, printf "%.9f" g.lon)
    Left _ -> ("", "")

-- | A footprint square in metres, written as GeoJSON lon/lat.
footprint :: String -> Double -> Double -> Double -> String
footprint bid bx by s =
    let corner (x, y) = let (la, lo) = ll x y in "[" <> lo <> "," <> la <> "]"
        ring = map corner [(bx, by), (bx + s, by), (bx + s, by + s), (bx, by + s), (bx, by)]
     in "{\"type\":\"Feature\",\"properties\":{\"id\":\"" <> bid <> "\"},\"geometry\":{\"type\":\"MultiPolygon\",\"coordinates\":[[[" <> concatMapSep ring <> "]]]}}"
  where
    concatMapSep = foldr1 (\a b -> a <> "," <> b)

addressFile :: [(String, String, Double, Double, String)] -> BL.ByteString
addressFile rows =
    BLC.pack . concat $
        "ADDR_GUID,LOC_GUID,BG_LATITUDE,BG_LONGITUDE,MAIL_POSTAL_CODE\r\n"
            : [a <> "," <> l <> "," <> la <> "," <> lo <> "," <> pc <> "\r\n" | (a, l, x, y, pc) <- rows, let (la, lo) = ll x y]

x0, y0 :: Double
x0 = 7224800
y0 = 928700

spec :: Spec
spec = describe "Modelling phases 2-7" $ do
    it "phase 3: inside, near and unmatched addresses, with the two nearest footprints" $
        withSystemTempDirectory "p3" $ \dir -> do
            let ud = dir </> "units" </> "R002_Toronto"
            createDirectoryIfMissing True ud
            writeFile (ud </> "footprints_odb.geojsonl") (unlines [footprint "A" x0 y0 20, footprint "B" (x0 + 40) y0 20])
            BL.writeFile
                (ud </> "addresses_nar.csv")
                ( addressFile
                    [ ("a1", "l1", x0 + 10, y0 + 10, "M5V 1A1") -- inside A
                    , ("a2", "l1", x0 + 10, y0 + 10, "M5V 1A1") -- same location (apartment)
                    , ("a3", "l3", x0 + 32, y0 + 10, "M5V 1A1") -- 12 m from A, 8 m from B
                    , ("a4", "l4", x0 + 500, y0 + 500, "M5V 1A1") -- far from everything
                    ]
                )
            r <- matchUnit MatchConfig{outDir = dir, maxDistance = 30} unit
            case r of
                Left e -> expectationFailure (show e)
                Right s -> (s.addresses, s.inside, s.near, s.unmatched, s.buildingsMatched, s.footprints) `shouldBe` (4, 2, 1, 1, 2, 2)
            out <- BL.readFile (ud </> "matched_addresses.csv")
            case csvRecords out of
                _ : rows -> do
                    map (\row -> (take 1 row, drop 6 row)) (take 1 rows)
                        `shouldBe` [(["a1"], ["A", "1", "0.00", "400.00", "B", "30.00", "2", "inside"])]
                    map (\row -> drop 13 row) rows `shouldBe` [["inside"], ["inside"], ["near"], ["none"]]
                    map (\row -> take 1 (drop 8 row)) (take 1 (drop 2 rows)) `shouldBe` [["8.00"]]
                [] -> expectationFailure "empty output"
    it "phase 2: nearest-neighbour distance statistics per location" $
        withSystemTempDirectory "p2" $ \dir -> do
            let ud = dir </> "units" </> "R002_Toronto"
            createDirectoryIfMissing True ud
            BL.writeFile (ud </> "addresses_nar.csv") (addressFile [("a" <> show i, "l" <> show i, x0 + 10 * fromIntegral i, y0, "M5V") | i <- [0 :: Int .. 6]])
            r <- locationStats dir unit
            fmap (\s -> (s.locations, round s.medianSpacing :: Int, s.isolated)) r `shouldBe` Right (7, 10, 0)
            out <- BL.readFile (ud </> "address_location_stats.csv")
            case csvRecords out of
                _ : row : _ -> take 6 (drop 3 row) `shouldSatisfy` (\c -> take 2 c == ["5", "10.00"] && take 1 (drop 2 c) == ["50.00"])
                _ -> expectationFailure "empty output"
    describe "phases 4-5: LiDAR request blocks" $ do
        it "covers every uncovered point with blocks of at most 500 km2" $ hedgehog $ do
            lat0 <- forAll (Gen.double (Range.linearFrac 42 60))
            lon0 <- forAll (Gen.double (Range.linearFrac (-130) (-60)))
            pts <- forAll (Gen.list (Range.linear 1001 1600) ((,) <$> Gen.double (Range.linearFrac lat0 (lat0 + 0.8)) <*> Gen.double (Range.linearFrac lon0 (lon0 + 1.2))))
            let plan = generateBlocks "R" 1000 18 2 [] pts
            assert (not (null plan.newBlocks))
            assert (all ((<= 500) . blockAreaKm2) plan.newBlocks)
            assert (all (\p -> coveringBlock plan.newBlocks p /= Nothing) pts)
        it "reruns on the same tracking file without new blocks (regression: file reopened while read lazily)" $
            withSystemTempDirectory "p45" $ \dir -> do
                let ud = dir </> "units" </> "R002_Toronto"
                createDirectoryIfMissing True ud
                BL.writeFile (ud </> "addresses_nar.csv") (addressFile [("a" <> show i, "l" <> show i, x0 + 37 * fromIntegral (i `mod` 40), y0 + 53 * fromIntegral (i `div` 40), "M5V") | i <- [0 :: Int .. 1199]])
                let env = Env{registryPath = "config/units.csv", cacheDir = dir </> "cache", pool = Nothing, logLine = const (pure ())}
                    req = (stepRequest StepLidarBlocks dir){units = Just ["R002"]}
                first <- runStep env req
                second <- runStep env req
                fmap (T.takeWhile (/= '(')) first `shouldBe` Right "lidar-blocks: 1 new blocks "
                fmap (T.takeWhile (/= '(')) second `shouldBe` Right "lidar-blocks: 0 new blocks "
        it "requests nothing at or under the threshold, and skips covered points" $ do
            let pts = [(45 + fromIntegral i * 1e-4, -75) | i <- [1 :: Int .. 1000]]
            (generateBlocks "R" 1000 18 2 [] pts).newBlocks `shouldBe` []
            let existing = [Block{blockId = "old", south = 44, west = -76, north = 46, east = -74, status = "received", terrainRequest = "", surfaceRequest = "", unitId = "R"}]
            (generateBlocks "R" 0 18 2 existing pts).uncoveredBefore `shouldBe` 0
    describe "phase 7: EnerGuide audits by FSA" $ do
        it "reads FSAs from postal codes" $
            map fsaOf ["t2p 1j9", "M5V1A1", "12345", ""] `shouldBe` [Just "T2P", Just "M5V", Nothing, Nothing]
        it "widens to the district, then the region, until the minimum" $ do
            let counts = Map.fromList [("M5V", 100), ("M5A", 50), ("M4C", 2000), ("T2P", 9000)]
                own = Set.fromList ["M5V"]
            (planGather 80 counts own).levels `shouldBe` Map.fromList [("M5V", 0)]
            (planGather 120 counts own).levels `shouldBe` Map.fromList [("M5V", 0), ("M5A", 1)]
            (planGather 1000 counts own) `shouldBe` GatherPlan{levels = Map.fromList [("M5V", 0), ("M5A", 1), ("M4C", 2)], audits = 2150}
        it "writes each unit's audits with level and year" $
            withSystemTempDirectory "p7" $ \dir -> do
                let ud = dir </> "units" </> "R002_Toronto"
                createDirectoryIfMissing True ud
                BL.writeFile (ud </> "addresses_nar.csv") (addressFile [("a1", "l1", x0, y0, "M5V 1A1")])
                let hdr = "EVALUATIONSID,EVALTYPE,CLIENTPCODE,PROVINCE\n"
                BL.writeFile (dir </> "2025.csv") (hdr <> "1,D,M5V,ON\n2,E,M5V,ON\n3,D,M5A,ON\n4,D,T2P,AB\n")
                BL.writeFile (dir </> "2026.csv") (hdr <> "5,N,m5v,ON\n6,D,M4C,ON\n")
                r <- runGather (const (pure ())) dir 4 [(2025, dir </> "2025.csv"), (2026, dir </> "2026.csv")] [unit]
                case r of
                    Right [(_, s)] -> (s.auditsGathered, s.selectedFsas, s.unitFsaCount, Map.toList s.byLevel) `shouldBe` (4, 2, 1, [(0, 3), (1, 1)])
                    other -> expectationFailure (show other)
                out <- BL.readFile (ud </> "training_audits_fsa.csv")
                csvRecords out
                    `shouldBe` [ ["EVALUATIONSID", "EVALTYPE", "CLIENTPCODE", "PROVINCE", "GATHER_LEVEL", "SOURCE_YEAR"]
                               , ["1", "D", "M5V", "ON", "0", "2025"]
                               , ["2", "E", "M5V", "ON", "0", "2025"]
                               , ["3", "D", "M5A", "ON", "1", "2025"]
                               , ["5", "N", "m5v", "ON", "0", "2026"]
                               ]
