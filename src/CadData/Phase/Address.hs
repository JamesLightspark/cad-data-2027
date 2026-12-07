{- | Phase 2 of the modelling process: @Address_ProcessLocations@.

For each distinct address location (@LOC_GUID@; apartments in one building
share a point), the distances in metres to the nearest N other locations, and
their minimum, maximum, median, mean and standard deviation. Later steps use
these for matching, filtering and QC (for example, a footprint far larger than
the local spacing). Written to @address_location_stats.csv@ per unit.
-}
module CadData.Phase.Address
    ( LocationSummary (..)
    , locationStats
    , neighbourStats
    , readLocations
    ) where

import CadData.Geo.Grid (nearest, pointGrid)
import CadData.Geo.Lambert (GeoPoint (..), LambertPoint (..), toStatCanLambert)
import CadData.Geo.Polygon (Pt (..))
import CadData.Registry.Parse (unitDirName)
import CadData.Registry.Types (RegistryId (..), Unit (..))
import CadData.Source.Nar.Row (csvLine, csvRecords, field, headerIndex, parseDouble)
import Control.Exception (IOException, try)
import Data.ByteString (ByteString)
import Data.ByteString.Builder (hPutBuilder)
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.List qualified as L
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import System.FilePath ((</>))
import System.IO (IOMode (WriteMode), withBinaryFile)
import Text.Printf (printf)

data LocationSummary = LocationSummary
    { locations :: !Int
    , medianSpacing :: !Double
    -- ^ Median over locations of the distance to the nearest other location, metres.
    , isolated :: !Int
    -- ^ Locations with no neighbour within the search limit.
    }
    deriving stock (Eq, Show)

-- | Distinct locations of a unit's @addresses_nar.csv@, in Lambert metres.
readLocations :: FilePath -> IO (Either Text [(ByteString, Pt)])
readLocations path = do
    r <- try (BL.readFile path)
    pure $ case r of
        Left (e :: IOException) -> Left (T.pack (show e))
        Right body -> case csvRecords body of
            [] -> Right []
            hdr : rows ->
                let h = headerIndex hdr
                    pt row = do
                        lat <- parseDouble (field h "BG_LATITUDE" row)
                        lon <- parseDouble (field h "BG_LONGITUDE" row)
                        either (const Nothing) (\q -> Just Pt{x = q.x, y = q.y}) (toStatCanLambert GeoPoint{lat, lon})
                 in Right (Map.toList (Map.fromList [(field h "LOC_GUID" row, p) | row <- rows, Just p <- [pt row]]))

-- | Distances to the nearest @n@ other points (closest first), searching up to @limit@ metres.
neighbourStats :: Int -> Double -> [(ByteString, Pt)] -> [(ByteString, Pt, [Double])]
neighbourStats n limit pts = [(k, p, [d | (j, d) <- nearest grid (n + 1) limit (dist p) p, j /= i]) | (i, (k, p)) <- zip [0 ..] pts]
  where
    vec = V.fromList (map snd pts)
    grid = pointGrid 50 (zip [0 ..] (V.toList vec))
    dist p j = maybe (1 / 0) (\q -> sqrt ((p.x - q.x) ^ (2 :: Int) + (p.y - q.y) ^ (2 :: Int))) (vec V.!? j)

-- | Write @address_location_stats.csv@ for one unit (N = 5, 2 km limit).
locationStats :: FilePath -> Unit -> IO (Either Text LocationSummary)
locationStats out u = do
    let dir = out </> "units" </> unitDirName u
    locsE <- readLocations (dir </> "addresses_nar.csv")
    case locsE of
        Left e -> pure (Left (u.registryId.text <> ": " <> e))
        Right locs -> do
            let rows = neighbourStats 5 2000 locs
                line (k, p, ds) = csvLine ([k, m p.x, m p.y, BC.pack (show (length ds))] <> summary ds)
                summary [] = ["", "", "", "", ""]
                summary ds =
                    let s = L.sort ds
                        cnt = fromIntegral (length ds) :: Double
                        mean = sum ds / cnt
                        sd = sqrt (sum [(d - mean) ^ (2 :: Int) | d <- ds] / cnt)
                     in [m (headOr 0 s), m (lastOr 0 s), m (median s), m mean, m sd]
                header = csvLine ["LOC_GUID", "X_3347", "Y_3347", "NEIGHBOURS", "MIN_M", "MAX_M", "MEDIAN_M", "MEAN_M", "SD_M"]
                firsts = L.sort [d | (_, _, d : _) <- rows]
            withBinaryFile (dir </> "address_location_stats.csv") WriteMode $ \h -> hPutBuilder h (header <> foldMap line rows)
            pure (Right LocationSummary{locations = length rows, medianSpacing = median firsts, isolated = length [() | (_, _, []) <- rows]})
  where
    m v = BC.pack (printf "%.2f" (v :: Double))
    headOr d xs = case xs of
        x : _ -> x
        [] -> d
    lastOr d xs = headOr d (reverse xs)
    median s = case s of
        [] -> 0
        _ ->
            let l = length s
             in if even l then (nth (l `div` 2 - 1) s + nth (l `div` 2) s) / 2 else nth (l `div` 2) s
    nth i xs = headOr 0 (drop i xs)
