-- | Longitude/latitude bounding boxes for registry units.
module CadData.Geo.BBox
    ( BBox (..)
    , contains
    , extend
    , fromPoints
    , pad
    , point
    , toList
    ) where

import CadData.Geo.Lambert (GeoPoint (..))

-- | Box in decimal degrees. Invariant: @minLon <= maxLon@ and @minLat <= maxLat@.
data BBox = BBox
    { minLon :: !Double
    , minLat :: !Double
    , maxLon :: !Double
    , maxLat :: !Double
    }
    deriving stock (Eq, Show)

-- | Degenerate box around one point.
point :: GeoPoint -> BBox
point p = BBox{minLon = p.lon, minLat = p.lat, maxLon = p.lon, maxLat = p.lat}

extend :: GeoPoint -> BBox -> BBox
extend p b =
    BBox
        { minLon = min b.minLon p.lon
        , minLat = min b.minLat p.lat
        , maxLon = max b.maxLon p.lon
        , maxLat = max b.maxLat p.lat
        }

fromPoints :: [GeoPoint] -> Maybe BBox
fromPoints [] = Nothing
fromPoints (p : ps) = Just (go (point p) ps)
  where
    go !b [] = b
    go !b (q : qs) = go (extend q b) qs

-- | Grow the box by the given number of degrees on every side.
pad :: Double -> BBox -> BBox
pad d b = BBox{minLon = b.minLon - d, minLat = b.minLat - d, maxLon = b.maxLon + d, maxLat = b.maxLat + d}

contains :: BBox -> GeoPoint -> Bool
contains b p = b.minLon <= p.lon && p.lon <= b.maxLon && b.minLat <= p.lat && p.lat <= b.maxLat

-- | @[minLon, minLat, maxLon, maxLat]@, the order STAC and the prototype's @nar_stats.json@ use.
toList :: BBox -> [Double]
toList b = [b.minLon, b.minLat, b.maxLon, b.maxLat]
