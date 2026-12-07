module CadData.Geo.PolygonGridSpec (spec) where

import CadData.Geo.Grid (nearest, pointGrid)
import CadData.Geo.Polygon (Building (..), Pt (..), buildingArea, buildingFromRings, contains, distanceTo)
import Data.List (sortOn)
import Data.Vector.Unboxed qualified as VU
import Hedgehog (forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

square :: Double -> Double -> Double -> [(Double, Double)]
square x0 y0 s = [(x0, y0), (x0 + s, y0), (x0 + s, y0 + s), (x0, y0 + s), (x0, y0)]

spec :: Spec
spec = describe "CadData.Geo.Polygon / Grid" $ do
    let withB rings k = maybe (expectationFailure "no building") k (buildingFromRings "b" [map VU.fromList rings])
    it "computes area net of holes" $
        withB [square 0 0 20, square 5 5 2] $ \b -> buildingArea b `shouldBe` 396
    it "tests containment, holes excluded, and measures distance outside" $
        withB [square 0 0 20, square 5 5 2] $ \b -> do
            map (contains b) [Pt 1 1, Pt 6 6, Pt 25 10] `shouldBe` [True, False, False]
            distanceTo b (Pt 1 1) `shouldBe` 0
            distanceTo b (Pt 25 10) `shouldBe` 5
            distanceTo b (Pt 23 24) `shouldBe` 5
            distanceTo b (Pt 6 6) `shouldBe` 1
    it "keeps the bounding box" $
        withB [square 10 20 5] $ \b -> (b.minX, b.minY, b.maxX, b.maxY) `shouldBe` (10, 20, 15, 25)
    it "finds the same k nearest points as brute force" $ hedgehog $ do
        pts <- forAll (Gen.list (Range.linear 1 200) ((,) <$> Gen.double (Range.linearFrac 0 2000) <*> Gen.double (Range.linearFrac 0 2000)))
        (qx, qy) <- forAll ((,) <$> Gen.double (Range.linearFrac (-100) 2100) <*> Gen.double (Range.linearFrac (-100) 2100))
        k <- forAll (Gen.int (Range.linear 1 6))
        let dist (ax, ay) = sqrt ((ax - qx) ^ (2 :: Int) + (ay - qy) ^ (2 :: Int))
            indexed = zip [0 :: Int ..] pts
            g = pointGrid 50 [(i, Pt px py) | (i, (px, py)) <- indexed]
            lookupD i = maybe (1 / 0) dist (lookup i indexed)
            got = map snd (nearest g k 5000 lookupD (Pt qx qy))
            want = take k (sortOn id (map dist pts))
        got === want
