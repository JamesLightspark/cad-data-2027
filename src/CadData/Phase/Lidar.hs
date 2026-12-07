{- | Phases 4 and 5 of the modelling process: @Lidar_GenerateSatBlocks@ and
@LiDAR_MatchingBlocks@.

LiDAR is requested from the federal geospatial platform in rectangular blocks
given by a south-west and a north-east corner in geographic coordinates
(NAD83), each at most 500 km², two requests per block (terrain and surface).
Blocks are kept in one tracking file, @<out>/lidar_blocks.csv@.

Generating: a unit's addresses not covered by any existing block are tiled.
If more than 1,000 are uncovered, each tile that holds uncovered addresses
becomes a new block: the tile is shrunk to the bounding box of its addresses
and grown by an overlap margin on every side (several kilometres, so edge
effects from the platform's NAD83 to UTM conversions are covered twice). Tiles
are sized so that a block, overlap included, never exceeds 500 km².

Matching: every address location gets the first block that covers it, written
to @address_lidar_blocks.csv@, and the unit's blocks are written as
@lidar_blocks.geojson@ for review.
-}
module CadData.Phase.Lidar
    ( Block (..)
    , BlockPlan (..)
    , blockAreaKm2
    , coveringBlock
    , generateBlocks
    , matchBlocks
    , readBlocks
    , unitLatLon
    , writeBlocks
    ) where

import CadData.Registry.Parse (unitDirName)
import CadData.Registry.Types (RegistryId (..), Unit (..))
import CadData.Source.Nar.Row (csvLine, csvRecords, field, headerIndex, parseDouble)
import Control.Exception (IOException, try)
import Data.Aeson (Value, encode, object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder (hPutBuilder)
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.List qualified as L
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8With, encodeUtf8)
import Data.Text.Encoding.Error (lenientDecode)
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.IO (IOMode (WriteMode), withBinaryFile)
import Text.Printf (printf)

data Block = Block
    { blockId :: !Text
    , south :: !Double
    , west :: !Double
    , north :: !Double
    , east :: !Double
    , status :: !Text
    -- ^ @to_request@, @requested@, @received@ (edited by whoever submits requests).
    , terrainRequest :: !Text
    , surfaceRequest :: !Text
    , unitId :: !Text
    }
    deriving stock (Eq, Show)

data BlockPlan = BlockPlan
    { uncoveredBefore :: !Int
    , newBlocks :: ![Block]
    , threshold :: !Int
    }
    deriving stock (Eq, Show)

kmPerDegLat :: Double
kmPerDegLat = 110.574

kmPerDegLon :: Double -> Double
kmPerDegLon lat = 111.320 * cos (lat * pi / 180)

-- | Area in km², measured with the longitude scale of the block's southern (wider) edge.
blockAreaKm2 :: Block -> Double
blockAreaKm2 b = (b.north - b.south) * kmPerDegLat * (b.east - b.west) * kmPerDegLon (min (abs b.south) (abs b.north))

coveringBlock :: [Block] -> (Double, Double) -> Maybe Block
coveringBlock bs (lat, lon) = L.find (\b -> lat >= b.south && lat <= b.north && lon >= b.west && lon <= b.east) bs

{- | New blocks for the uncovered points (lat, lon) of one unit. Tiles have a
core of @coreKm@ and an overlap of @overlapKm@ per side; the defaults (18 km
and 2 km) give at most 22 × 22 = 484 km² per block.
-}
generateBlocks :: Text -> Int -> Double -> Double -> [Block] -> [(Double, Double)] -> BlockPlan
generateBlocks uid thresholdN coreKm overlapKm existing pts =
    BlockPlan{uncoveredBefore = length uncovered, newBlocks = if length uncovered > thresholdN then blocks else [], threshold = thresholdN}
  where
    uncovered = [p | p <- pts, coveringBlock existing p == Nothing]
    -- Longitude degrees per km are smallest at the southern edge, so sizing tiles there keeps them within the km budget everywhere north of it.
    refLat = case map (abs . fst) uncovered of
        [] -> 0
        ls -> max 0 (minimum ls - coreKm / kmPerDegLat)
    dLat = coreKm / kmPerDegLat
    dLon = coreKm / kmPerDegLon (min 89 refLat)
    tileOf (lat, lon) = (floor (lat / dLat) :: Int, floor (lon / dLon) :: Int)
    tiles = Map.toList (Map.fromListWith (<>) [(tileOf p, [p]) | p <- uncovered])
    blocks = mapMaybe mk (zip [1 :: Int ..] tiles)
    mk (n, (_, ps)) = do
        let lats = map fst ps
            lons = map snd ps
            s = minimum lats
            nth = maximum lats
            oLat = overlapKm / kmPerDegLat
            oLon = overlapKm / kmPerDegLon (max 0 (min (abs s) (abs nth) - oLat))
        _ <- if null ps then Nothing else Just ()
        pure
            Block
                { blockId = uid <> "-" <> T.pack (printf "%03d" n)
                , south = s - oLat
                , west = minimum lons - oLon
                , north = nth + oLat
                , east = maximum lons + oLon
                , status = "to_request"
                , terrainRequest = ""
                , surfaceRequest = ""
                , unitId = uid
                }

blockHeader :: [ByteString]
blockHeader = ["BLOCK_ID", "SOUTH", "WEST", "NORTH", "EAST", "AREA_KM2", "STATUS", "TERRAIN_REQUEST_ID", "SURFACE_REQUEST_ID", "UNIT"]

readBlocks :: FilePath -> IO (Either Text [Block])
readBlocks path = do
    exists <- doesFileExist path
    if not exists
        then pure (Right [])
        else do
            -- Read strictly: the same file is rewritten right after.
            r <- try (BS.readFile path)
            pure $ case r of
                Left (e :: IOException) -> Left (T.pack (show e))
                Right body -> case csvRecords (BL.fromStrict body) of
                    [] -> Right []
                    hdr : rows ->
                        let h = headerIndex hdr
                            t k row = decodeUtf8With lenientDecode (field h k row)
                            d k row = parseDouble (field h k row)
                         in Right
                                [ Block{blockId = t "BLOCK_ID" row, south = s, west = w, north = n, east = e, status = t "STATUS" row, terrainRequest = t "TERRAIN_REQUEST_ID" row, surfaceRequest = t "SURFACE_REQUEST_ID" row, unitId = t "UNIT" row}
                                | row <- rows
                                , Just s <- [d "SOUTH" row]
                                , Just w <- [d "WEST" row]
                                , Just n <- [d "NORTH" row]
                                , Just e <- [d "EAST" row]
                                ]

writeBlocks :: FilePath -> [Block] -> IO ()
writeBlocks path bs = withBinaryFile path WriteMode $ \h -> hPutBuilder h (csvLine blockHeader <> foldMap row bs)
  where
    row b = csvLine [encodeUtf8 b.blockId, c b.south, c b.west, c b.north, c b.east, BC.pack (printf "%.1f" (blockAreaKm2 b)), encodeUtf8 b.status, encodeUtf8 b.terrainRequest, encodeUtf8 b.surfaceRequest, encodeUtf8 b.unitId]
    c v = BC.pack (printf "%.6f" (v :: Double))

-- | Distinct address locations (latitude, longitude) of a unit's @addresses_nar.csv@.
unitLatLon :: FilePath -> Unit -> IO (Either Text [(Double, Double)])
unitLatLon out u = do
    r <- try (BL.readFile (out </> "units" </> unitDirName u </> "addresses_nar.csv"))
    pure $ case r of
        Left (e :: IOException) -> Left (u.registryId.text <> ": " <> T.pack (show e))
        Right body -> case csvRecords body of
            hdr : rows ->
                let h = headerIndex hdr
                 in Right (Map.elems (Map.fromList [(field h "LOC_GUID" row, (la, lo)) | row <- rows, Just la <- [parseDouble (field h "BG_LATITUDE" row)], Just lo <- [parseDouble (field h "BG_LONGITUDE" row)]]))
            [] -> Right []

-- | Address locations to blocks for one unit; returns (locations, covered).
matchBlocks :: FilePath -> [Block] -> Unit -> IO (Either Text (Int, Int))
matchBlocks out bs u = do
    let dir = out </> "units" </> unitDirName u
    r <- try (BL.readFile (dir </> "addresses_nar.csv"))
    case r of
        Left (e :: IOException) -> pure (Left (u.registryId.text <> ": " <> T.pack (show e)))
        Right body -> do
            let locs = case csvRecords body of
                    hdr : rows ->
                        let h = headerIndex hdr
                         in Map.toList (Map.fromList [(field h "LOC_GUID" row, (la, lo)) | row <- rows, Just la <- [parseDouble (field h "BG_LATITUDE" row)], Just lo <- [parseDouble (field h "BG_LONGITUDE" row)]])
                    [] -> []
                hits = [(k, coveringBlock bs p) | (k, p) <- locs]
                used = L.nub [b | (_, Just b) <- hits]
            withBinaryFile (dir </> "address_lidar_blocks.csv") WriteMode $ \h ->
                hPutBuilder h (csvLine ["LOC_GUID", "BLOCK_ID"] <> foldMap (\(k, mb) -> csvLine [k, maybe "" (encodeUtf8 . (.blockId)) mb]) hits)
            BL.writeFile (dir </> "lidar_blocks.geojson") (encode (featureCollection used))
            pure (Right (length hits, length [() | (_, Just _) <- hits]))

featureCollection :: [Block] -> Value
featureCollection bs =
    object
        [ "type" .= ("FeatureCollection" :: Text)
        , "features"
            .= [ object
                    [ "type" .= ("Feature" :: Text)
                    , "properties" .= object ["block_id" .= b.blockId, "status" .= b.status, "area_km2" .= blockAreaKm2 b]
                    , "geometry" .= object ["type" .= ("Polygon" :: Text), "coordinates" .= [[[b.west, b.south], [b.east, b.south], [b.east, b.north], [b.west, b.north], [b.west, b.south]]]]
                    ]
               | b <- bs
               ]
        ]
