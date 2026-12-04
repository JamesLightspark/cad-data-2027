module CadData.Source.Nar.RowSpec (spec) where

import CadData.Source.Nar.Row (csvLine, csvRecords, entryProvince, fallbackCoords, formatCoord, headerIndex, locKey, parseDouble, splitRecord)
import Data.ByteString.Builder (toLazyByteString)
import Data.ByteString.Char8 qualified as BC
import Data.Maybe (fromMaybe)
import Hedgehog (forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "CadData.Source.Nar.Row" $ do
    describe "splitRecord" $ do
        it "splits plain fields, keeping empties" $
            splitRecord "a,,b," `shouldBe` ["a", "", "b", ""]
        it "handles quoted commas and doubled quotes" $
            splitRecord "1,\"MAIN, ST\",\"say \"\"hi\"\"\",x" `shouldBe` ["1", "MAIN, ST", "say \"hi\"", "x"]
        it "keeps a stray quote inside an unquoted field" $
            splitRecord "12\" PIPE,b" `shouldBe` ["12\" PIPE", "b"]
    describe "csvRecords" $ do
        it "drops a BOM, CRLF and blank lines; joins quoted newlines" $
            csvRecords "\xEF\xBB\xBFh1,h2\r\n\r\na,\"x\r\ny\"\r\nb,c\r\n"
                `shouldBe` [["h1", "h2"], ["a", "x\ny"], ["b", "c"]]
        it "replaces invalid UTF-8 with U+FFFD" $
            csvRecords "a,b\xFF\n" `shouldBe` [["a", "b\xEF\xBF\xBD"]]
    describe "locKey" $ do
        it "packs canonical GUIDs and keeps case distinct" $ do
            locKey "0a1b2c3d-0000-4000-8000-00000000abcd" `shouldBe` locKey "0a1b2c3d-0000-4000-8000-00000000abcd"
            locKey "0a1b2c3d-0000-4000-8000-00000000abcd" == locKey "0A1B2C3D-0000-4000-8000-00000000ABCD" `shouldBe` False
        it "is injective: equal keys iff equal strings" $ hedgehog $ do
            let hexc = Gen.element "0123456789abcdefABCDEF"
                guid = do
                    parts <- mapM (\n -> Gen.list (Range.singleton n) hexc) [8, 4, 4, 4, 12]
                    pure (BC.pack (concatMap (<> "-") (init parts) <> last parts))
                anyKey = Gen.choice [guid, BC.pack <$> Gen.string (Range.linear 0 40) Gen.alphaNum]
            a <- forAll anyKey
            b <- forAll (Gen.choice [pure a, anyKey])
            (locKey a == locKey b) === (a == b)
    describe "parseDouble" $
        it "reads numbers like Python's float()" $ do
            map parseDouble ["1.5", " 2 ", "-.5", "3.", "1e3", "+4", "abc", "", "nan", "1.2.3"]
                `shouldBe` [Just 1.5, Just 2, Just (-0.5), Just 3, Just 1000, Just 4, Nothing, Nothing, Nothing, Nothing]
    it "formats coordinates with seven decimals" $
        map formatCoord [43.65, -79.38320000004, 0] `shouldBe` ["43.6500000", "-79.3832000", "0.0000000"]
    it "quotes output fields only when needed, CRLF line ending" $
        toLazyByteString (csvLine ["a", "MAIN, ST", "say \"hi\"", ""]) `shouldBe` "a,\"MAIN, ST\",\"say \"\"hi\"\"\",\r\n"
    it "finds the province code in entry names" $
        map entryProvince ["Addresses/Address_35_part_1.csv", "Locations/Location_48.csv", "README.txt"]
            `shouldBe` [Just "35", Just "48", Nothing]
    describe "fallbackCoords" $ do
        let h = headerIndex ["BG_X", "BG_Y"]
        it "converts BG_X/BG_Y (EPSG:3347) when the row has no latitude" $ do
            let (la, lo) = fallbackCoords h ["7224817.5", "928699.1"]
                d s = fromMaybe 999 (parseDouble s)
            abs (d la - 43.6532) `shouldSatisfy` (< 2e-6)
            abs (d lo + 79.3832) `shouldSatisfy` (< 2e-6)
        it "prefers the row's own latitude/longitude" $
            fallbackCoords (headerIndex ["BG_LATITUDE", "BG_LONGITUDE", "BG_X", "BG_Y"]) ["1.5", "2.5", "7224817.5", "928699.1"] `shouldBe` ("1.5", "2.5")
        it "is empty when nothing parses" $
            fallbackCoords h ["", "x"] `shouldBe` ("", "")
