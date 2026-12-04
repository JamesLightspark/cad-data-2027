{- | Microsoft Canadian Building Footprints (2019 imagery, ODbL), the fallback
for units without ODB municipal footprints.

Each province is a zip holding one GeoJSON FeatureCollection written one
feature per line. A feature goes to every unit whose NAR bounding box, padded
by 0.005 degrees, contains the mean of its outer ring's vertices. Matching
lines are copied unchanged to @<out>/units/<id>_<name>/footprints_microsoft.geojsonl@,
and counts are merged into @<out>/footprint_stats.json@. Same rules as the
Python prototype, so outputs compare byte for byte.
-}
module CadData.Source.Microsoft
    ( FootprintConfig (..)
    , footprintZipName
    , msBaseUrl
    , msProvinceFile
    , ringCentroid
    , runFootprints
    ) where

import CadData.Archive.Zip (ZipEntry (..), readCentralDirectory, withEntryContents)
import CadData.Geo.BBox (BBox, contains, pad)
import CadData.Geo.Lambert (GeoPoint (..))
import CadData.Registry.Parse (unitDirName)
import CadData.Registry.Types (RegistryId (..), Unit (..))
import CadData.Source.Nar.Types (NarError (..))
import Control.Exception (finally)
import Control.Monad (foldM, forM_)
import Data.Aeson (Value (..), decodeStrict', eitherDecodeStrict', encode, toJSON)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BLC
import Data.Foldable (toList)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Scientific (toRealFloat)
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))
import System.IO (BufferMode (BlockBuffering), Handle, IOMode (WriteMode), hClose, hSetBinaryMode, hSetBuffering, openFile)

msBaseUrl :: Text
msBaseUrl = "https://usbuildingdata.blob.core.windows.net/canadian-buildings-v2/"

-- | File stem Microsoft uses for a province code.
msProvinceFile :: Text -> Maybe Text
msProvinceFile p = lookup (T.toUpper p) table
  where
    table =
        [ ("AB", "Alberta"), ("BC", "BritishColumbia"), ("MB", "Manitoba"), ("NB", "NewBrunswick")
        , ("NL", "NewfoundlandAndLabrador"), ("NT", "NorthwestTerritories"), ("NS", "NovaScotia")
        , ("NU", "Nunavut"), ("ON", "Ontario"), ("PE", "PrinceEdwardIsland"), ("QC", "Quebec")
        , ("SK", "Saskatchewan"), ("YT", "YukonTerritory")
        ]

-- | @MS_<Name>.zip@, the local name under @<out>/raw@ (as the prototype).
footprintZipName :: Text -> Text
footprintZipName stem = "MS_" <> stem <> ".zip"

data FootprintConfig = FootprintConfig
    { outDir :: !FilePath
    , province :: !Text
    , zipPath :: !FilePath
    , units :: ![(Unit, BBox)]
    -- ^ Units of this province with their NAR bounding boxes.
    , logLine :: !(Text -> IO ())
    }

-- | Mean of the vertices (the prototype's "centroid"), summed left to right.
ringCentroid :: [(Double, Double)] -> Maybe GeoPoint
ringCentroid [] = Nothing
ringCentroid pts = Just GeoPoint{lon = sx / n, lat = sy / n}
  where
    (sx, sy, n) = go 0 0 0 pts
    go !ax !ay !c [] = (ax, ay, c)
    go !ax !ay !c ((x, y) : rest) = go (ax + x) (ay + y) (c + 1) rest

-- | Outer ring of a feature line, if the line is a polygon feature.
featureRing :: ByteString -> Maybe [(Double, Double)]
featureRing line = do
    v <- decodeStrict' line
    Object o <- Just v
    Object geom <- KM.lookup "geometry" o
    Array rings <- KM.lookup "coordinates" geom
    Array ring <- headMay (toList rings)
    traverse pt (toList ring)
  where
    headMay xs = case xs of
        x : _ -> Just x
        [] -> Nothing
    pt p = case p of
        Array a -> case toList a of
            Number x : Number y : _ -> Just (toRealFloat x, toRealFloat y)
            _ -> Nothing
        _ -> Nothing

{- | Split one province zip into per-unit footprint files. Returns the count per
unit (every unit given gets an entry, possibly 0).
-}
runFootprints :: FootprintConfig -> IO (Either NarError (Map RegistryId Int))
runFootprints cfg = do
    dirE <- readCentralDirectory cfg.zipPath
    case dirE of
        Left e -> pure (Left (NarZip e))
        Right entries -> do
            handles <- newIORef Map.empty
            let boxes = [(u, pad 0.005 b) | (u, b) <- cfg.units]
                geo = [e | e <- entries, any (`T.isSuffixOf` T.toLower e.path) [".geojson", ".json"]]
                count0 = Map.fromList [(u.registryId, 0 :: Int) | (u, _) <- cfg.units]
            -- Every unit gets a file, even an empty one, as in the prototype.
            forM_ cfg.units $ \(u, _) -> unitHandle handles u
            result <-
                foldM
                    ( \acc e -> case acc of
                        Left err -> pure (Left err)
                        Right counts -> do
                            r <- withEntryContents cfg.zipPath e $ \body -> foldM (step handles boxes) counts (BLC.lines body)
                            pure (either (Left . NarZip) Right r)
                    )
                    (Right count0)
                    geo
                    `finally` (readIORef handles >>= mapM_ hClose)
            case result of
                Left err -> pure (Left err)
                Right counts -> do
                    mergeStats cfg.outDir counts
                    cfg.logLine ("footprints " <> cfg.province <> " " <> T.pack (show (sum (Map.elems counts))))
                    pure (Right counts)
  where
    step handles boxes counts raw = do
        let line = BC.dropWhileEnd (== ',') (BC.strip (BL.toStrict raw))
            looksLikeFeature = "{\"type\":\"Feature\"" `BS.isPrefixOf` line || "\"Feature\"" `BS.isInfixOf` BS.take 40 line
        if not looksLikeFeature
            then pure counts
            else case featureRing line >>= ringCentroid of
                Nothing -> pure counts
                Just c -> do
                    let hits = [u | (u, b) <- boxes, contains b c]
                    forM_ hits $ \u -> do
                        h <- unitHandle handles u
                        BS.hPut h line >> BS.hPut h "\n"
                    pure $! foldr (Map.adjust (+ 1) . (.registryId)) counts hits
    unitHandle :: IORef (Map RegistryId Handle) -> Unit -> IO Handle
    unitHandle handles u = do
        open <- readIORef handles
        case Map.lookup u.registryId open of
            Just h -> pure h
            Nothing -> do
                let dir = cfg.outDir </> "units" </> unitDirName u
                createDirectoryIfMissing True dir
                h <- openFile (dir </> "footprints_microsoft.geojsonl") WriteMode
                hSetBinaryMode h True
                hSetBuffering h (BlockBuffering (Just (1024 * 1024)))
                modifyIORef' handles (Map.insert u.registryId h)
                pure h

mergeStats :: FilePath -> Map RegistryId Int -> IO ()
mergeStats out counts = do
    let p = out </> "footprint_stats.json"
    exists <- doesFileExist p
    prev <-
        if exists
            then either (const KM.empty) asObject . eitherDecodeStrict' <$> BS.readFile p
            else pure KM.empty
    BL.writeFile p (encode (Object (foldr (\(k, n) m -> KM.insert (Key.fromText k.text) (toJSON n) m) prev (Map.toList counts))))
  where
    asObject v = case v of
        Object o -> o
        _ -> KM.empty
