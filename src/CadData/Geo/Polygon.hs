{- | Planar polygons in metres (StatCan Lambert, EPSG:3347): area, point in
polygon, point-to-polygon distance. A building is one or more polygons, each
an outer ring followed by holes.
-}
module CadData.Geo.Polygon
    ( Building (..)
    , Pt (..)
    , Ring
    , buildingArea
    , buildingFromRings
    , contains
    , distanceTo
    ) where

import Data.Text (Text)
import Data.Vector.Unboxed qualified as VU

data Pt = Pt {x :: !Double, y :: !Double}
    deriving stock (Eq, Show)

-- | Closed or open ring of (x, y) vertices in metres.
type Ring = VU.Vector (Double, Double)

data Building = Building
    { buildingId :: !Text
    , polygons :: ![[Ring]]
    -- ^ Each polygon: outer ring, then holes.
    , minX :: !Double
    , minY :: !Double
    , maxX :: !Double
    , maxY :: !Double
    }
    deriving stock (Eq, Show)

buildingFromRings :: Text -> [[Ring]] -> Maybe Building
buildingFromRings bid polys = case [p | r <- concat polys, p <- VU.toList r] of
    [] -> Nothing
    (x0, y0) : rest ->
        let step (a, b, c, d) (px, py) = (min a px, min b py, max c px, max d py)
            (a', b', c', d') = go step (x0, y0, x0, y0) rest
         in Just Building{buildingId = bid, polygons = polys, minX = a', minY = b', maxX = c', maxY = d'}
  where
    go _ acc [] = acc
    go f !acc (p : ps) = go f (f acc p) ps

-- | Shoelace area of a ring (absolute value).
ringArea :: Ring -> Double
ringArea r
    | n < 3 = 0
    | otherwise = abs (VU.sum (VU.imap term r)) / 2
  where
    n = VU.length r
    term i (x1, y1) = let (x2, y2) = r VU.! ((i + 1) `mod` n) in x1 * y2 - x2 * y1

-- | Footprint area in square metres: outer rings minus holes.
buildingArea :: Building -> Double
buildingArea b = sum [outer - sum (map ringArea holes) | (o : holes) <- b.polygons, let outer = ringArea o]

-- | Even-odd ray casting over one ring.
inRing :: Pt -> Ring -> Bool
inRing p r = VU.ifoldl' step False r
  where
    n = VU.length r
    step acc i (xi, yi) =
        let (xj, yj) = r VU.! ((i + n - 1) `mod` n)
            crosses = (yi > p.y) /= (yj > p.y) && p.x < (xj - xi) * (p.y - yi) / (yj - yi) + xi
         in if crosses then not acc else acc

-- | Inside some polygon's outer ring and none of its holes.
contains :: Building -> Pt -> Bool
contains b p
    | p.x < b.minX || p.x > b.maxX || p.y < b.minY || p.y > b.maxY = False
    | otherwise = or [inRing p o && not (any (inRing p) holes) | (o : holes) <- b.polygons]

-- | 0 inside, otherwise the shortest distance in metres to any edge.
distanceTo :: Building -> Pt -> Double
distanceTo b p
    | contains b p = 0
    | otherwise = minimum (1 / 0 : [ringDistance r | poly <- b.polygons, r <- poly])
  where
    ringDistance r
        | VU.length r == 0 = 1 / 0
        | VU.length r == 1 = let (ax, ay) = VU.head r in sqrt ((p.x - ax) ^ (2 :: Int) + (p.y - ay) ^ (2 :: Int))
        | otherwise = VU.minimum (VU.imap (\i a -> segment a (r VU.! ((i + 1) `mod` VU.length r))) r)
    segment (ax, ay) (bx, by) =
        let dx = bx - ax
            dy = by - ay
            len2 = dx * dx + dy * dy
            t = if len2 == 0 then 0 else max 0 (min 1 (((p.x - ax) * dx + (p.y - ay) * dy) / len2))
            cx = ax + t * dx
            cy = ay + t * dy
         in sqrt ((p.x - cx) ^ (2 :: Int) + (p.y - cy) ^ (2 :: Int))
