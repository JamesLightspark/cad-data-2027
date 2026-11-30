module CadData.Geo.LambertSpec (spec) where

import CadData.Geo.Lambert (GeoPoint (..), LambertPoint (..), ProjectionError (..), fromStatCanLambert, toStatCanLambert)
import Hedgehog (annotateShow, diff, failure, forAll)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

-- | Reference points projected with PROJ (pyproj 3.8, EPSG:4326 -> EPSG:3347), metres rounded to 0.1.
data Fixture = Fixture
    { name :: String
    , geo :: GeoPoint
    , lam :: LambertPoint
    }

fixtures :: [Fixture]
fixtures =
    [ Fixture{name = "Calgary", geo = GeoPoint{lat = 51.0447, lon = -114.0719}, lam = LambertPoint{x = 4685505.4, y = 1922632.9}}
    , Fixture{name = "Toronto", geo = GeoPoint{lat = 43.6532, lon = -79.3832}, lam = LambertPoint{x = 7224817.5, y = 928699.1}}
    , Fixture{name = "Halifax", geo = GeoPoint{lat = 44.6488, lon = -63.5752}, lam = LambertPoint{x = 8412589.8, y = 1441177.0}}
    , Fixture{name = "Vancouver", geo = GeoPoint{lat = 49.2827, lon = -123.1207}, lam = LambertPoint{x = 4018834.4, y = 2007337.2}}
    , Fixture{name = "Montreal", geo = GeoPoint{lat = 45.5017, lon = -73.5673}, lam = LambertPoint{x = 7631760.6, y = 1244624.6}}
    ]

spec :: Spec
spec = describe "CadData.Geo.Lambert" $ do
    describe "fromStatCanLambert" $ do
        it "matches PROJ for reference cities" $
            mapM_ checkInverse fixtures
        it "rejects non-finite input" $
            fromStatCanLambert LambertPoint{x = nan, y = 0} `shouldBe` Left NonFiniteInput
    describe "toStatCanLambert" $ do
        it "matches PROJ for reference cities" $
            mapM_ checkForward fixtures
        it "rejects latitudes beyond the poles" $
            toStatCanLambert GeoPoint{lat = 91, lon = 0} `shouldBe` Left OutsideDomain
    it "round-trips any point in Canada" $ hedgehog $ do
        la <- forAll $ Gen.double (Range.linearFrac 41.5 83.5)
        lo <- forAll $ Gen.double (Range.linearFrac (-141) (-52))
        case toStatCanLambert GeoPoint{lat = la, lon = lo} >>= fromStatCanLambert of
            Left err -> annotateShow err >> failure
            Right back -> diff (max (abs (back.lat - la)) (abs (back.lon - lo))) (<) 1e-9
  where
    nan = 0 / 0 :: Double

-- 0.1 m rounding in the fixtures is about 1e-6 degrees.
checkInverse :: Fixture -> IO ()
checkInverse f = case fromStatCanLambert f.lam of
    Left err -> expectationFailure (f.name <> ": " <> show err)
    Right g -> max (abs (g.lat - f.geo.lat)) (abs (g.lon - f.geo.lon)) `shouldSatisfy` (< 2e-6)

checkForward :: Fixture -> IO ()
checkForward f = case toStatCanLambert f.geo of
    Left err -> expectationFailure (f.name <> ": " <> show err)
    Right p -> max (abs (p.x - f.lam.x)) (abs (p.y - f.lam.y)) `shouldSatisfy` (< 0.1)
