module CadData.Geo.BBoxSpec (spec) where

import CadData.Geo.BBox (BBox (..), contains, fromPoints, pad, toList)
import CadData.Geo.Lambert (GeoPoint (..))
import Hedgehog (assert, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "CadData.Geo.BBox" $ do
    it "is Nothing for no points" $
        fromPoints [] `shouldBe` Nothing
    it "lists coordinates as [minLon, minLat, maxLon, maxLat]" $
        fmap toList (fromPoints [GeoPoint{lat = 1, lon = 2}, GeoPoint{lat = -3, lon = 5}]) `shouldBe` Just [2, -3, 5, 1]
    it "contains every input point, and is tight" $ hedgehog $ do
        pts <- forAll (Gen.list (Range.linear 1 50) (GeoPoint <$> Gen.double (Range.linearFrac 41 84) <*> Gen.double (Range.linearFrac (-141) (-52))))
        case fromPoints pts of
            Nothing -> assert False
            Just b -> do
                assert (all (contains b) pts)
                b.minLat === minimum (map (.lat) pts)
                b.maxLon === maximum (map (.lon) pts)
                assert (all (contains (pad 0.01 b)) pts)
