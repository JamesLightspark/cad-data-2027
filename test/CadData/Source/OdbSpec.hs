module CadData.Source.OdbSpec (spec) where

import CadData.Gdal (VectorFeature (..), foldVector)
import CadData.Registry.Types (CsdCode (..), RegistryId (..), Unit (..))
import CadData.Source.Odb (OdbConfig (..), csdFilter, odbFiles, runOdb)
import CadData.TestZip (TestEntry (..), writeTestZip)
import Data.Aeson (Value (..), decodeStrict')
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy.Char8 qualified as BLC
import Data.Foldable (toList)
import Data.Map.Strict qualified as Map
import Data.Scientific (toRealFloat)
import Data.Text (Text)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

-- | Square building, 20 m a side, at a StatCan Lambert (EPSG:3347) position.
building :: Text -> Text -> Double -> Double -> BLC.ByteString
building bid csd x y =
    BLC.pack
        ( "{\"type\":\"Feature\",\"properties\":{\"id\":\"" <> show' bid <> "\",\"csduid\":\"" <> show' csd <> "\",\"year_built\":\"..\",\"floors\":null},"
            <> "\"geometry\":{\"type\":\"MultiPolygon\",\"coordinates\":[[[["
            <> show x <> "," <> show y <> "],[" <> show (x + 20) <> "," <> show y <> "],[" <> show (x + 20) <> "," <> show (y + 20) <> "],[" <> show x <> "," <> show y <> "]]]]}}"
        )
  where
    show' = filter (/= '"') . show

collection :: [BLC.ByteString] -> BLC.ByteString
collection fs =
    "{\"type\":\"FeatureCollection\",\"crs\":{\"type\":\"name\",\"properties\":{\"name\":\"urn:ogc:def:crs:EPSG::3347\"}},\"features\":["
        <> BLC.intercalate "," fs
        <> "]}"

fixture :: BLC.ByteString
fixture =
    collection
        [ building "t1" "3520005" 7224817.5 928699.1 -- Toronto
        , building "t2" "3520005" 7224917.5 928699.1
        , building "m1" "3521005" 7205000.0 920000.0 -- Mississauga
        , building "x1" "3599999" 7300000.0 930000.0 -- not a target
        ]

unit :: Text -> Text -> [Text] -> Unit
unit rid nm cs = Unit{registryId = RegistryId{text = rid}, name = nm, prov = "ON", wave = "Done", csdCodes = [CsdCode{text = c} | c <- cs]}

firstVertex :: VectorFeature -> Maybe (Double, Double)
firstVertex f = do
    g <- f.geometry
    Object o <- decodeStrict' g
    Array polys <- KM.lookup "coordinates" o
    Array poly : _ <- Just (toList polys)
    Array ring : _ <- Just (toList poly)
    Array pt : _ <- Just (toList ring)
    Number x : Number y : _ <- Just (toList pt)
    pure (toRealFloat x, toRealFloat y)

spec :: Spec
spec = describe "CadData.Source.Odb / CadData.Gdal" $ do
    it "names the ODB v3 zips per province" $ do
        odbFiles "on" `shouldBe` ["ODB_v3_ON_1.zip", "ODB_v3_ON_2.zip", "ODB_v3_ON_3.zip"]
        odbFiles "AB" `shouldBe` ["ODB_v3_AB.zip"]
        odbFiles "NU" `shouldBe` []
    it "builds an escaped csduid filter" $
        csdFilter ["3520005", "x'y"] `shouldBe` "csduid IN ('3520005','x''y')"
    it "reads, filters and reprojects EPSG:3347 to lon/lat" $
        withSystemTempDirectory "odb" $ \dir -> do
            let p = dir </> "b.geojson"
            BLC.writeFile p fixture
            r <- foldVector p "csduid IN ('3520005')" [] (\acc f -> pure (Right (f : acc)))
            case r of
                Left e -> expectationFailure (show e)
                Right fs -> do
                    length fs `shouldBe` 2
                    case firstVertex (last fs) of
                        Just (lon, lat) -> (abs (lon + 79.3832), abs (lat - 43.6532)) `shouldSatisfy` (\(a, b) -> a < 2e-6 && b < 2e-6)
                        Nothing -> expectationFailure "no geometry"
                    lookup "year_built" (fields (last fs)) `shouldBe` Just (Just "..")
                    lookup "floors" (fields (last fs)) `shouldBe` Just Nothing
    it "reports a missing dataset as an error value" $ do
        r <- foldVector "/nonexistent/x.gpkg" "" () (\a _ -> pure (Right a))
        either (const True) (const False) r `shouldBe` True
    it "splits a zipped province file by unit CSD, first unit wins" $
        withSystemTempDirectory "odb" $ \dir -> do
            let z = dir </> "ODB_v3_ON_1.zip"
            writeTestZip z [TestEntry{name = "ODB_v3_ON_1.geojson", body = fixture, deflate = True}]
            let units = [unit "R002" "Toronto" ["3520005"], unit "R004" "Peel" ["3521005", "3520005"], unit "R099" "Empty" ["3500001"]]
            r <- runOdb OdbConfig{outDir = dir, province = "ON", zips = [z], units, logLine = const (pure ())}
            fmap Map.toList r `shouldBe` Right [(RegistryId{text = "R002"}, 2), (RegistryId{text = "R004"}, 1), (RegistryId{text = "R099"}, 0)]
            toronto <- BC.readFile (dir </> "units" </> "R002_Toronto" </> "footprints_odb.geojsonl")
            map (fmap (const ()) . (decodeStrict' :: BC.ByteString -> Maybe Value)) (BC.lines toronto) `shouldBe` [Just (), Just ()]
            BC.readFile (dir </> "units" </> "R099_Empty" </> "footprints_odb.geojsonl") >>= (`shouldBe` "")
  where
    fields f = f.fields
