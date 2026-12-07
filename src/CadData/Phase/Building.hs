{- | Phase 3 of the modelling process: @Building_CompareLocations@ and
@Building_MatchAddressToBuild@.

Each address point (from @addresses_nar.csv@) is compared with the unit's
building footprints (@footprints_odb.geojsonl@, else
@footprints_microsoft.geojsonl@). The two nearest footprints within 200 m are
tagged with their distances, the "geometry inside building" flag is set when
the point falls inside a footprint, and the address is matched to the
containing or nearest footprint if it is within the distance limit (default
30 m); MATCH is @inside@, @near@ or @none@. Distances are in metres in StatCan
Lambert (EPSG:3347), a conformal projection: city-scale distances agree with
UTM well within a metre, and every unit uses one projection.

Output, @matched_addresses.csv@: one row per address, plus per-unit counts in
@<out>/match_stats.json@.
-}
module CadData.Phase.Building
    ( MatchConfig (..)
    , MatchStats (..)
    , loadFootprints
    , matchUnit
    ) where

import CadData.Geo.Grid (boxGrid, nearest)
import CadData.Geo.Lambert (GeoPoint (..), LambertPoint (..), toStatCanLambert)
import CadData.Geo.Polygon (Building (..), Pt (..), buildingArea, buildingFromRings, contains, distanceTo)
import CadData.Registry.Parse (unitDirName)
import CadData.Registry.Types (RegistryId (..), Unit (..))
import CadData.Source.Nar.Row (csvLine, csvRecords, field, headerIndex, parseDouble)
import Control.Exception (IOException, try)
import Data.Aeson (Value (..), decodeStrict')
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString qualified as BS
import Data.ByteString.Builder (Builder, hPutBuilder)
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BLC
import Data.Foldable (toList)
import Data.IntMap.Strict qualified as IM
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Scientific (toRealFloat)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Vector qualified as V
import Data.Vector.Unboxed qualified as VU
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.IO (IOMode (WriteMode), withBinaryFile)
import Text.Printf (printf)

data MatchConfig = MatchConfig
    { outDir :: !FilePath
    , maxDistance :: !Double
    -- ^ Metres; an address farther than this from every footprint stays unmatched.
    }

data MatchStats = MatchStats
    { addresses :: !Int
    , inside :: !Int
    -- ^ Address point inside its matched footprint.
    , near :: !Int
    -- ^ Matched to the nearest footprint within the limit.
    , unmatched :: !Int
    , noCoords :: !Int
    , buildingsMatched :: !Int
    , footprints :: !Int
    , footprintSource :: !Text
    }
    deriving stock (Eq, Show)

{- | Footprints of one GeoJSON-lines file, projected to Lambert. Lines that are
not polygon features are skipped. The id is the feature's @id@ property, else
its line number.
-}
loadFootprints :: Text -> FilePath -> IO (Either Text (V.Vector Building))
loadFootprints prefix path = do
    r <- try (BL.readFile path)
    pure $ case r of
        Left (e :: IOException) -> Left (T.pack (show e))
        Right body -> Right (V.fromList (mapMaybe parse (zip [1 :: Int ..] (BLC.lines body))))
  where
    parse (n, raw) = do
        Object o <- decodeStrict' (BL.toStrict raw)
        Object g <- KM.lookup "geometry" o
        String gt <- KM.lookup "type" g
        coords <- KM.lookup "coordinates" g
        polys <- case gt of
            "Polygon" -> pure <$> polygon coords
            "MultiPolygon" -> arr coords >>= traverse polygon
            _ -> Nothing
        let bid = case KM.lookup "properties" o >>= propId of
                Just t -> t
                Nothing -> prefix <> T.pack (show n)
        buildingFromRings bid polys
    propId v = case v of
        Object p -> case KM.lookup "id" p of
            Just (String t) | not (T.null t) -> Just t
            Just (Number s) -> Just (T.pack (show (round (toRealFloat s :: Double) :: Integer)))
            _ -> Nothing
        _ -> Nothing
    arr v = case v of
        Array a -> Just (toList a)
        _ -> Nothing
    polygon v = arr v >>= traverse ring
    ring v = VU.fromList <$> (arr v >>= traverse vertex)
    vertex v = case arr v of
        Just (Number lon : Number lat : _) ->
            case toStatCanLambert GeoPoint{lat = toRealFloat lat, lon = toRealFloat lon} of
                Right q -> Just (q.x, q.y)
                Left _ -> Nothing
        _ -> Nothing

-- | Match one unit's addresses to its footprints and write @matched_addresses.csv@.
matchUnit :: MatchConfig -> Unit -> IO (Either Text MatchStats)
matchUnit cfg u = do
    let dir = cfg.outDir </> "units" </> unitDirName u
        odb = dir </> "footprints_odb.geojsonl"
        ms = dir </> "footprints_microsoft.geojsonl"
    hasOdb <- nonEmpty odb
    hasMs <- nonEmpty ms
    let source
            | hasOdb = Just ("odb", odb)
            | hasMs = Just ("microsoft", ms)
            | otherwise = Nothing
    case source of
        Nothing -> pure (Left (u.registryId.text <> ": no footprints (run cad-cli odb or footprints first)"))
        Just (srcName, srcPath) -> do
            bsE <- loadFootprints (srcName <> "-") srcPath
            addrE <- try (BL.readFile (dir </> "addresses_nar.csv"))
            case (bsE, addrE) of
                (Left e, _) -> pure (Left (u.registryId.text <> ": " <> e))
                (_, Left (e :: IOException)) -> pure (Left (u.registryId.text <> ": " <> T.pack (show e)))
                (Right bs, Right addrBody) -> do
                    let stats = run srcName bs addrBody
                    withBinaryFile (dir </> "matched_addresses.csv") WriteMode $ \h -> hPutBuilder h (fst stats)
                    pure (Right (snd stats))
  where
    nonEmpty p = do
        e <- doesFileExist p
        if e then (> 0) . BS.length <$> BS.readFile p else pure False
    run srcName bs body =
        let grid = boxGrid 50 [(i, (b.minX, b.minY, b.maxX, b.maxY)) | (i, b) <- zip [0 ..] (V.toList bs)]
            rows = case csvRecords body of
                hdr : rs -> let h = headerIndex hdr in map (parseRow h) rs
                [] -> []
            -- One search per distinct location; apartments share their building's point.
            locMatches =
                Map.fromList
                    [ (loc, search p)
                    | (_, loc, Just p, _, _) <- rows
                    ]
            -- The two nearest footprints are tagged out to the search radius; only those within the limit are matches.
            searchRadius = max 200 cfg.maxDistance
            search p = nearest grid 2 searchRadius (\i -> maybe (1 / 0) (`distanceTo` p) (bs V.!? i)) p
            isMatch d = d <= cfg.maxDistance
            perBuilding = IM.fromListWith (+) [(i, 1 :: Int) | (_, loc, Just _, _, _) <- rows, Just ((i, d) : _) <- [Map.lookup loc locMatches], isMatch d]
            line (addr, loc, mp, la, lo) = case mp of
                Nothing -> (csvLine [addr, loc, la, lo, "", "", "", "", "", "", "", "", "", "no_coords"], "no_coords")
                Just p -> case Map.findWithDefault [] loc locMatches of
                    [] -> (csvLine [addr, loc, la, lo, m p.x, m p.y, "", "", "", "", "", "", "", "none"], "none")
                    (i, d) : rest ->
                        let b = bs V.!? i
                            status
                                | isIn = "inside"
                                | isMatch d = "near"
                                | otherwise = "none"
                            isIn = maybe False (`contains` p) b
                            second = case rest of
                                (j, d2) : _ -> [maybe "" (encodeUtf8 . (.buildingId)) (bs V.!? j), m d2]
                                [] -> ["", ""]
                         in ( csvLine
                                ( [addr, loc, la, lo, m p.x, m p.y, maybe "" (encodeUtf8 . (.buildingId)) b, if isIn then "1" else "0", m d, maybe "" (m . buildingArea) b]
                                    <> second
                                    <> [BC.pack (show (IM.findWithDefault 0 i perBuilding)), encodeUtf8 status]
                                )
                            , status
                            )
            outLines = map line rows
            header = csvLine ["ADDR_GUID", "LOC_GUID", "LATITUDE", "LONGITUDE", "X_3347", "Y_3347", "BUILDING_ID", "INSIDE", "DIST_M", "BUILDING_AREA_M2", "BUILDING2_ID", "DIST2_M", "ADDRESSES_ON_BUILDING", "MATCH"]
            count k = length [() | (_, s) <- outLines, s == (k :: Text)]
            st =
                MatchStats
                    { addresses = length rows
                    , inside = count "inside"
                    , near = count "near"
                    , unmatched = count "none"
                    , noCoords = count "no_coords"
                    , buildingsMatched = IM.size perBuilding
                    , footprints = V.length bs
                    , footprintSource = srcName
                    }
         in (header <> foldMap fst outLines, st) :: (Builder, MatchStats)
    parseRow h r =
        let la = field h "BG_LATITUDE" r
            lo = field h "BG_LONGITUDE" r
            p = do
                lat <- parseDouble la
                lon <- parseDouble lo
                either (const Nothing) (\q -> Just Pt{x = q.x, y = q.y}) (toStatCanLambert GeoPoint{lat, lon})
         in (field h "ADDR_GUID" r, field h "LOC_GUID" r, p, la, lo)
    m v = BC.pack (printf "%.2f" (v :: Double))

