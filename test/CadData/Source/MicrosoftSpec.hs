module CadData.Source.MicrosoftSpec (spec) where

import CadData.Geo.BBox (BBox (..))
import CadData.Geo.Lambert (GeoPoint (..))
import CadData.Registry.Types (CsdCode (..), RegistryId (..), Unit (..))
import CadData.Source.Microsoft (FootprintConfig (..), ringCentroid, runFootprints)
import CadData.TestZip (TestEntry (..), writeTestZip)
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BLC
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldBe)

unit :: Text -> Text -> Unit
unit rid nm = Unit{registryId = RegistryId{text = rid}, name = nm, prov = "ON", wave = "Done", csdCodes = [CsdCode{text = "1"}]}

square :: Double -> Double -> BL.ByteString
square x y =
    BLC.pack
        ( "{\"type\":\"Feature\",\"geometry\":{\"type\":\"Polygon\",\"coordinates\":[[["
            <> show x <> "," <> show y <> "],[" <> show (x + 0.001) <> "," <> show y <> "],["
            <> show (x + 0.001) <> "," <> show (y + 0.001) <> "],[" <> show x <> "," <> show y <> "]]]},\"properties\":{}}"
        )

spec :: Spec
spec = describe "CadData.Source.Microsoft" $ do
    it "uses the mean of the ring's vertices" $
        ringCentroid [(0, 0), (2, 0), (2, 2), (0, 0)] `shouldBe` Just GeoPoint{lon = 1, lat = 0.5}
    it "splits features by padded unit box, skipping non-feature lines" $
        withSystemTempDirectory "ms" $ \dir -> do
            let z = dir </> "MS_Ontario.zip"
                a = square (-79.40) 43.70 -- inside Toronto's box
                b = square (-75.70) 45.40 -- inside Ottawa's box
                edge = square (-79.004) 43.70 -- outside Toronto's box but within the 0.005 padding
                far = square (-90) 50
                body =
                    BLC.unlines
                        [ "{\"type\":\"FeatureCollection\",\"features\":["
                        , a <> ","
                        , "  " <> b <> ",  "
                        , edge <> ","
                        , far <> ","
                        , "{\"type\":\"Feature\",\"geometry\":null}"
                        , "]}"
                        ]
                toronto = (unit "R002" "Toronto", BBox{minLon = -79.6, minLat = 43.6, maxLon = -79.0, maxLat = 43.9})
                ottawa = (unit "R007" "Ottawa", BBox{minLon = -76.0, minLat = 45.2, maxLon = -75.5, maxLat = 45.5})
                hamilton = (unit "R008" "Hamilton", BBox{minLon = -80.0, minLat = 43.1, maxLon = -79.7, maxLat = 43.3})
            writeTestZip z [TestEntry{name = "Ontario.geojson", body, deflate = True}]
            r <- runFootprints FootprintConfig{outDir = dir, province = "ON", zipPath = z, units = [toronto, ottawa, hamilton], logLine = const (pure ())}
            fmap Map.toList r `shouldBe` Right [(RegistryId{text = "R002"}, 2), (RegistryId{text = "R007"}, 1), (RegistryId{text = "R008"}, 0)]
            BL.readFile (dir </> "units" </> "R002_Toronto" </> "footprints_microsoft.geojsonl") >>= (`shouldBe` BLC.unlines [a, edge])
            BL.readFile (dir </> "units" </> "R007_Ottawa" </> "footprints_microsoft.geojsonl") >>= (`shouldBe` BLC.unlines [b])
            BL.readFile (dir </> "units" </> "R008_Hamilton" </> "footprints_microsoft.geojsonl") >>= (`shouldBe` "")
