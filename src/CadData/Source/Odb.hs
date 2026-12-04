{- | StatCan Open Database of Buildings v3 (April 2025): municipal and provincial
footprints, the preferred footprint source where a unit is covered.

Each province is one or more zipped GeoPackages (Ontario in three, Québec in
two) with MULTIPOLYGON geometries in StatCan Lambert and a @csduid@ column. A
unit's buildings are the features whose @csduid@ is one of its CSDs (first unit
listing a CSD wins), read straight from the zip through GDAL (@/vsizip/@) with an
attribute filter, reprojected to EPSG:4326, and written as GeoJSON lines to
@<out>/units/<id>_<name>/footprints_odb.geojsonl@. Counts are merged into
@<out>/odb_stats.json@; a unit with 0 features needs the Microsoft fallback.
-}
module CadData.Source.Odb
    ( OdbConfig (..)
    , csdFilter
    , odbBaseUrl
    , odbFiles
    , runOdb
    ) where

import CadData.Archive.Zip (ZipEntry (..), readCentralDirectory)
import CadData.Gdal (GdalError (..), VectorFeature (..), foldVector)
import CadData.Registry.Parse (csdToUnit, unitDirName)
import CadData.Registry.Types (CsdCode (..), RegistryId (..), Unit (..))
import Control.Exception (finally)
import Control.Monad (join)
import Data.Aeson (Value (..), eitherDecodeStrict', encode, object, toJSON, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (createDirectoryIfMissing, doesFileExist, makeAbsolute)
import System.FilePath ((</>))
import System.IO (BufferMode (BlockBuffering), Handle, IOMode (WriteMode), hClose, hSetBinaryMode, hSetBuffering, openFile)

odbBaseUrl :: Text
odbBaseUrl = "https://www150.statcan.gc.ca/pub/34-26-0001/2018001/zip/"

-- | Zip file names (without directory) for a province; empty if ODB v3 has none (Nunavut).
odbFiles :: Text -> [Text]
odbFiles p = case T.toUpper p of
    "ON" -> ["ODB_v3_ON_1.zip", "ODB_v3_ON_2.zip", "ODB_v3_ON_3.zip"]
    "QC" -> ["ODB_v3_QC_1.zip", "ODB_v3_QC_2.zip"]
    q | q `elem` ["NL", "PE", "NS", "NB", "MB", "SK", "AB", "BC", "YT", "NT"] -> ["ODB_v3_" <> q <> ".zip"]
    _ -> []

-- | OGR SQL filter on @csduid@ (codes are digits; quotes are escaped anyway).
csdFilter :: [Text] -> Text
csdFilter cs = "csduid IN (" <> T.intercalate "," ["'" <> T.replace "'" "''" c <> "'" | c <- cs] <> ")"

data OdbConfig = OdbConfig
    { outDir :: !FilePath
    , province :: !Text
    , zips :: ![FilePath]
    -- ^ This province's ODB zips (local or cached).
    , units :: ![Unit]
    -- ^ Selected units of this province, registry order.
    , logLine :: !(Text -> IO ())
    }

{- | Split the province's buildings by unit. Every unit gets a file and a count
(possibly 0).
-}
runOdb :: OdbConfig -> IO (Either Text (Map RegistryId Int))
runOdb cfg = do
    let c2u = csdToUnit cfg.units
        byId = Map.fromList [(u.registryId, u) | u <- cfg.units]
        csdUnit = Map.fromList [(c.text, rid) | (c, rid) <- Map.toList c2u]
        count0 = Map.fromList [(u.registryId, 0 :: Int) | u <- cfg.units]
    handles <- newIORef Map.empty
    mapM_ (unitHandle handles) cfg.units
    result <-
        go handles byId csdUnit count0 cfg.zips
            `finally` (readIORef handles >>= mapM_ hClose)
    case result of
        Left e -> pure (Left e)
        Right counts -> do
            mergeStats cfg.outDir counts
            cfg.logLine ("odb " <> cfg.province <> " " <> T.pack (show (sum (Map.elems counts))) <> " buildings")
            pure (Right counts)
  where
    go _ _ _ counts [] = pure (Right counts)
    go handles byId csdUnit counts (z : zs) = do
        dirE <- readCentralDirectory z
        case dirE of
            Left e -> pure (Left (T.pack (z <> ": " <> show e)))
            Right entries -> do
                absZip <- makeAbsolute z
                -- GeoPackages (ODB v3); GeoJSON is accepted too (tests, hand-made extracts).
                let layers = [e.path | e <- entries, any (`T.isSuffixOf` T.toLower e.path) [".gpkg", ".geojson"]]
                r <- foldLayers handles byId csdUnit counts [T.pack ("/vsizip/" <> absZip <> "/") <> l | l <- layers]
                case r of
                    Left e -> pure (Left e)
                    Right counts' -> cfg.logLine ("odb " <> T.pack z <> " done") >> go handles byId csdUnit counts' zs
    foldLayers _ _ _ counts [] = pure (Right counts)
    foldLayers handles byId csdUnit counts (p : ps) = do
        r <- foldVector (T.unpack p) (csdFilter (Map.keys csdUnit)) counts (step handles byId csdUnit)
        case r of
            Left e -> pure (Left (p <> ": " <> e.message))
            Right counts' -> foldLayers handles byId csdUnit counts' ps
    step handles byId csdUnit counts f =
        case join (lookup "csduid" f.fields) >>= (`Map.lookup` csdUnit) >>= (`Map.lookup` byId) of
            Nothing -> pure (Right counts)
            Just u -> do
                h <- unitHandle handles u
                let props = object [Key.fromText k .= v | (k, v) <- f.fields]
                    geom = fromMaybe "null" f.geometry
                BL.hPut h ("{\"type\":\"Feature\",\"geometry\":" <> BL.fromStrict geom <> ",\"properties\":" <> encode props <> "}\n")
                pure (Right $! Map.adjust (+ 1) u.registryId counts)
    unitHandle :: IORef (Map RegistryId Handle) -> Unit -> IO Handle
    unitHandle handles u = do
        open <- readIORef handles
        case Map.lookup u.registryId open of
            Just h -> pure h
            Nothing -> do
                let dir = cfg.outDir </> "units" </> unitDirName u
                createDirectoryIfMissing True dir
                h <- openFile (dir </> "footprints_odb.geojsonl") WriteMode
                hSetBinaryMode h True
                hSetBuffering h (BlockBuffering (Just (1024 * 1024)))
                modifyIORef' handles (Map.insert u.registryId h)
                pure h

mergeStats :: FilePath -> Map RegistryId Int -> IO ()
mergeStats out counts = do
    let p = out </> "odb_stats.json"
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
