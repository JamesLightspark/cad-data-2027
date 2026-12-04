module CadData.Source.Nar.IngestSpec (spec) where

import CadData.Registry.Types (CsdCode (..), RegistryId (..), Unit (..))
import CadData.Source.Nar.Ingest (NarConfig (..), runNar)
import CadData.Source.Nar.Row (csvRecords, parseDouble)
import CadData.Source.Nar.Types (NarError (..), NarSummary (..), UnitStats (..))
import CadData.TestZip (TestEntry (..), writeTestZip)
import Data.Aeson (Value (..), eitherDecodeStrict', toJSON)
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BLC
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

unit :: Text -> Text -> Text -> [Text] -> Unit
unit rid nm pv cs = Unit{registryId = RegistryId{text = rid}, name = nm, prov = pv, wave = "Done", csdCodes = [CsdCode{text = c} | c <- cs]}

-- R001 and R002 both list 3520005; R001 comes first and wins it.
testUnits :: [Unit]
testUnits =
    [ unit "R001" "Alpha" "ON" ["3520005"]
    , unit "R002" "Beta, Town" "ON" ["3520005", "3521005"]
    , unit "R003" "Gamma" "AB" ["4806016"]
    ]

g :: Int -> BL.ByteString
g i = BLC.pack ("00000000-0000-4000-8000-" <> pad (show i))
  where
    pad s = replicate (12 - length s) '0' <> s

csv :: [[BL.ByteString]] -> BL.ByteString
csv = BLC.concat . map (\r -> BLC.intercalate "," r <> "\r\n")

locHeader, addrHeader :: [BL.ByteString]
locHeader = ["LOC_GUID", "CSD_CODE", "BG_LATITUDE", "BG_LONGITUDE"]
addrHeader = ["LOC_GUID", "ADDR_GUID", "APT_NO_LABEL", "CIVIC_NO", "CIVIC_NO_SUFFIX", "OFFICIAL_STREET_NAME", "OFFICIAL_STREET_TYPE", "OFFICIAL_STREET_DIR", "PROV_CODE", "CSD_ENG_NAME", "MAIL_MUN_NAME", "MAIL_POSTAL_CODE", "BG_X", "BG_Y", "BU_N_CIVIC_ADD", "BU_USE"]

addr :: Int -> Int -> BL.ByteString -> BL.ByteString -> BL.ByteString -> BL.ByteString -> [BL.ByteString]
addr loc a street bx by use = [g loc, g (1000 + a), "", BLC.pack (show a), "", street, "ST", "", "35", "Town", "TOWN", "A1A1A1", bx, by, "1", use]

fixtureZip :: FilePath -> IO ()
fixtureZip path =
    writeTestZip
        path
        [ TestEntry{name = "Locations/Location_35.csv", deflate = True, body = "\xEF\xBB\xBF" <> csv (locHeader : [[g 1, "3520005", "43.1", "-79.1"], [g 2, "3521005", "43.2", "-79.2"], [g 3, "3599999", "43.3", "-79.3"], [g 4, "3520005", "", ""]])}
        , TestEntry{name = "Locations/Location_48.csv", deflate = True, body = csv (locHeader : [[g 5, "4806016", "51.0", "-114.0"]])}
        , TestEntry{name = "Locations/Location_59.csv", deflate = True, body = csv (locHeader : [[g 6, "5915022", "49.2", "-123.1"]])}
        , TestEntry
            { name = "Addresses/Address_35_part_1.csv"
            , deflate = True
            , body =
                csv
                    ( addrHeader
                        : [ addr 1 1 "MAIN" "" "" "1"
                          , addr 1 2 "MAIN" "" "" "1"
                          , addr 2 3 "SIDE" "" "" "3"
                          , addr 3 4 "ELSEWHERE" "" "" "1"
                          , addr 4 5 "\"KING, WEST\"" "7224817.5" "928699.1" "2"
                          ]
                    )
            }
        , TestEntry{name = "Addresses/Address_48.csv", deflate = False, body = csv (addrHeader : [addr 5 7 "CENTRE" "" "" "1"])}
        ]

spec :: Spec
spec = describe "CadData.Source.Nar.Ingest" $ do
    it "joins addresses to target locations and writes per-unit files and stats" $
        withSystemTempDirectory "nar" $ \dir -> do
            let zipFile = dir </> "NAR_TEST.zip"
                out = dir </> "out"
            fixtureZip zipFile
            r <- runNar NarConfig{zipPath = zipFile, outDir = out, units = testUnits, provinces = Nothing, logLine = const (pure ())}
            case r of
                Left err -> expectationFailure (show err)
                Right s -> do
                    s.release `shouldBe` "NAR_TEST"
                    s.locationsKept `shouldBe` 4
                    s.addressRowsRead `shouldBe` 6
                    Map.toList s.perUnit
                        `shouldBe` [ (RegistryId{text = "R001"}, UnitStats{addresses = 3, residential = 3, noCoords = 0, locations = 2, residentialLocations = 2})
                                   , (RegistryId{text = "R002"}, UnitStats{addresses = 1, residential = 0, noCoords = 0, locations = 1, residentialLocations = 0})
                                   , (RegistryId{text = "R003"}, UnitStats{addresses = 1, residential = 1, noCoords = 0, locations = 1, residentialLocations = 1})
                                   ]
            alpha <- BS.readFile (out </> "units" </> "R001_Alpha" </> "addresses_nar.csv")
            case csvRecords (BL.fromStrict alpha) of
                hdr : rows -> do
                    hdr `shouldBe` ["ADDR_GUID", "LOC_GUID", "APT_NO_LABEL", "CIVIC_NO", "CIVIC_NO_SUFFIX", "OFFICIAL_STREET_NAME", "OFFICIAL_STREET_TYPE", "OFFICIAL_STREET_DIR", "CSD_CODE", "CSD_ENG_NAME", "MAIL_MUN_NAME", "MAIL_POSTAL_CODE", "BG_LATITUDE", "BG_LONGITUDE", "BG_X", "BG_Y", "BU_USE", "BU_N_CIVIC_ADD", "PROV_CODE"]
                    length rows `shouldBe` 3
                    take 1 rows `shouldBe` [[BL.toStrict (g 1001), BL.toStrict (g 1), "", "1", "", "MAIN", "ST", "", "3520005", "Town", "TOWN", "A1A1A1", "43.1", "-79.1", "", "", "1", "1", "35"]]
                    case drop 2 rows of
                        [row] -> do
                            take 1 (drop 5 row) `shouldBe` ["KING, WEST"]
                            let num i = fromMaybe 999 (parseDouble (head' (drop i row)))
                            abs (num 12 - 43.6532) `shouldSatisfy` (< 2e-6)
                            abs (num 13 + 79.3832) `shouldSatisfy` (< 2e-6)
                        other -> expectationFailure (show other)
                [] -> expectationFailure "empty output"
            BS.readFile (out </> "units" </> "R002_Beta_ Town" </> "addresses_nar.csv") >>= \b -> length (csvRecords (BL.fromStrict b)) `shouldBe` 2
            statsJson <- BS.readFile (out </> "nar_stats.json")
            case eitherDecodeStrict' statsJson of
                Right (Object o) -> do
                    KM.lookup "release" o `shouldBe` Just (String "NAR_TEST")
                    fmap keysOf (KM.lookup "stats" o) `shouldBe` Just ["R001", "R002", "R003"]
                    (KM.lookup "bbox" o >>= objLookup "R003") `shouldBe` Just (toJSON [-114, 51, -114, 51 :: Double])
                other -> expectationFailure (show other)
    it "merges into an existing nar_stats.json and runs per province" $
        withSystemTempDirectory "nar" $ \dir -> do
            let zipFile = dir </> "NAR_TEST.zip"
                out = dir </> "out"
            fixtureZip zipFile
            r1 <- runNar NarConfig{zipPath = zipFile, outDir = out, units = testUnits, provinces = Just ["AB"], logLine = const (pure ())}
            fmap (Map.keys . (.perUnit)) r1 `shouldBe` Right [RegistryId{text = "R003"}]
            r2 <- runNar NarConfig{zipPath = zipFile, outDir = out, units = testUnits, provinces = Just ["ON"], logLine = const (pure ())}
            fmap (Map.keys . (.perUnit)) r2 `shouldBe` Right [RegistryId{text = "R001"}, RegistryId{text = "R002"}]
            statsJson <- BS.readFile (out </> "nar_stats.json")
            case eitherDecodeStrict' statsJson of
                Right (Object o) -> fmap keysOf (KM.lookup "stats" o) `shouldBe` Just ["R001", "R002", "R003"]
                other -> expectationFailure (show other)
    it "rejects an unknown province" $
        withSystemTempDirectory "nar" $ \dir -> do
            fixtureZip (dir </> "z.zip")
            r <- runNar NarConfig{zipPath = dir </> "z.zip", outDir = dir, units = testUnits, provinces = Just ["XX"], logLine = const (pure ())}
            fmap (const ()) r `shouldBe` Left (NarUnknownProvince "XX")
  where
    keysOf v = case v of
        Object o -> map fst (KM.toList o)
        _ -> []
    objLookup k v = case v of
        Object o -> KM.lookup k o
        _ -> Nothing
    head' xs = case xs of
        x : _ -> x
        [] -> ""
