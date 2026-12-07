{- | Uniform grid index over planar items (points or bounding boxes, in metres)
with an exact k-nearest search: rings of cells are visited outward from the
query point, and the search stops once the k-th best distance is no larger
than the distance to any unvisited cell.
-}
module CadData.Geo.Grid
    ( Grid
    , boxGrid
    , nearest
    , pointGrid
    ) where

import CadData.Geo.Polygon (Pt (..))
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IM
import Data.IntSet qualified as IS
import Data.List qualified as L

data Grid = Grid
    { cellSize :: !Double
    , cells :: !(IntMap [Int])
    }

cellOf :: Double -> Double -> Int
cellOf size v = floor (v / size)

-- Cells are keyed by packing (column, row); Lambert metres keep both well under 2^28 cells.
key :: Int -> Int -> Int
key cx cy = cx * 268435456 + cy

pointGrid :: Double -> [(Int, Pt)] -> Grid
pointGrid size items =
    Grid{cellSize = size, cells = IM.fromListWith (<>) [(key (cellOf size p.x) (cellOf size p.y), [i]) | (i, p) <- items]}

-- | Items registered in every cell their box (minX, minY, maxX, maxY) touches.
boxGrid :: Double -> [(Int, (Double, Double, Double, Double))] -> Grid
boxGrid size items =
    Grid
        { cellSize = size
        , cells =
            IM.fromListWith
                (<>)
                [ (key cx cy, [i])
                | (i, (x0, y0, x1, y1)) <- items
                , cx <- [cellOf size x0 .. cellOf size x1]
                , cy <- [cellOf size y0 .. cellOf size y1]
                ]
        }

{- | Up to @k@ distinct items nearest to the point, closest first, no farther
than @maxDist@. @dist@ gives an item's exact distance to the point.
-}
nearest :: Grid -> Int -> Double -> (Int -> Double) -> Pt -> [(Int, Double)]
nearest g k maxDist dist p = go 0 IS.empty []
  where
    cx = cellOf g.cellSize p.x
    cy = cellOf g.cellSize p.y
    maxRing = ceiling (maxDist / g.cellSize) + 1 :: Int
    ringCells r
        | r == 0 = [(cx, cy)]
        | otherwise =
            [(cx + dx, cy + dy) | dx <- [-r .. r], dy <- [-r, r]]
                <> [(cx + dx, cy + dy) | dx <- [-r, r], dy <- [-r + 1 .. r - 1]]
    go r seen best
        | r > maxRing = best
        | otherwise =
            let items = [i | (a, b) <- ringCells r, i <- IM.findWithDefault [] (key a b) g.cells, not (IS.member i seen)]
                seen' = L.foldl' (flip IS.insert) seen items
                scored = [(i, d) | i <- IS.toList (IS.fromList items), let d = dist i, d <= maxDist]
                best' = take k (L.sortOn snd (best <> scored))
                -- Anything in a cell beyond ring r is at least r cells away.
                done = length best' == k && all ((<= fromIntegral r * g.cellSize) . snd) best'
             in if done then best' else go (r + 1) seen' best'
