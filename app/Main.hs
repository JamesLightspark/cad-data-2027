-- | @cad-cli@: command-line entry point for data gathering.
module Main (main) where

import CadData.Db (DbError (..), runDb, setupDb, withDb)
import CadData.Db.Conditioning (NarLatest (..), latestNar)
import CadData.Db.Nar (recordNarRun)
import CadData.Db.Outputs (OutputRow (..), recordOutputs)
import CadData.Http (CachedFile (..), Http, download, newHttp)
import CadData.Manifest (writeManifest)
import CadData.Db.Registry (ImportSummary (..), importUnits, listUnits)
import CadData.Registry.Parse (readRegistryFile, selectUnits, unitDirName)
import CadData.Registry.Types (RegistryId (..), Unit (..))
import CadData.Source.Lidar (readNarBoxes, searchTiles, stacSearchUrl, writeLidarIndex)
import CadData.Source.Microsoft (FootprintConfig (..), footprintZipName, msBaseUrl, msProvinceFile, runFootprints)
import CadData.Source.Odb (OdbConfig (..), odbBaseUrl, odbFiles, runOdb)
import CadData.Source.Nar.Compare (compareOutputs, renderReport)
import CadData.Source.Nar.Ingest (NarConfig (..), runNar)
import CadData.Source.Nar.Release (FetchedRelease (..), candidateReleases, fetchLatestNar, narBaseUrl)
import CadData.Source.Nar.Types (NarSummary (..))
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Text.IO qualified as TIO
import Data.Time (utctDay)
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Database.Persist.Sql (ConnectionPool)
import Options.Applicative
    ( Parser
    , auto
    , command
    , execParser
    , fullDesc
    , help
    , helper
    , hsubparser
    , info
    , long
    , metavar
    , option
    , optional
    , progDesc
    , strOption
    , value
    , (<**>)
    )
import System.Environment (lookupEnv)
import System.Exit (exitFailure)
import System.Directory (createDirectoryIfMissing, createFileLink, doesFileExist, doesPathExist, getFileSize, makeAbsolute, removeFile)
import System.FilePath (takeDirectory, (</>))
import System.IO (hFlush, hSetEncoding, stderr, stdout, utf8)

data Global = Global
    { database :: Maybe String
    , registry :: FilePath
    , cache :: FilePath
    }

data NarOpts = NarOpts
    { zipFile :: Maybe FilePath
    , out :: FilePath
    , unitIds :: Maybe Text
    , provs :: Maybe Text
    }

data CompareOpts = CompareOpts
    { ours :: FilePath
    , theirs :: FilePath
    , unitList :: Text
    , tol :: Double
    , report :: Maybe FilePath
    }

data LidarOpts = LidarOpts
    { lidarOut :: FilePath
    , lidarUnits :: Maybe Text
    , stac :: Text
    }

data FootprintOpts = FootprintOpts
    { fpOut :: FilePath
    , fpUnits :: Maybe Text
    , fpProvs :: Maybe Text
    }

data Command
    = Nar NarOpts
    | Footprints FootprintOpts
    | Odb FootprintOpts
    | Manifest FilePath
    | Lidar LidarOpts
    | NarCompare CompareOpts
    | DbSetup
    | RegistryImport
    | RegistryList

main :: IO ()
main = do
    -- Unit names include accents (Québec, Lévis): never depend on the locale.
    mapM_ (`hSetEncoding` utf8) [stdout, stderr]
    (g, cmd) <- execParser (info (((,) <$> globalOpts <*> commands) <**> helper) (fullDesc <> progDesc "HomeIQ Canada-wide data gathering"))
    envDb <- lookupEnv "CAD_DATABASE_URL"
    let g' = g{database = maybe envDb Just g.database}
    case cmd of
        Nar o -> runNarCommand g' o
        Lidar o -> runLidarCommand g' o
        Footprints o -> runFootprintsCommand g' o
        Odb o -> runOdbCommand g' o
        Manifest o -> loadUnits g' Nothing >>= writeManifest o >>= \p -> logMsg ("wrote " <> T.pack p)
        NarCompare o -> runCompareCommand g' o
        DbSetup -> withPool g' $ \pool -> setupDb pool >>= \applied -> logMsg ("database ready; " <> tshow (length applied) <> " migration statements applied")
        RegistryImport -> registryImport g'
        RegistryList -> withPool g' registryList

globalOpts :: Parser Global
globalOpts =
    Global
        <$> optional (strOption (long "database" <> metavar "CONNINFO" <> help "PostgreSQL connection string (default: $CAD_DATABASE_URL)"))
        <*> strOption (long "registry" <> metavar "CSV" <> value "config/units.csv" <> help "Registry units (default config/units.csv)")
        <*> strOption (long "cache" <> metavar "DIR" <> value "data/cache" <> help "Download cache (default data/cache)")

commands :: Parser Command
commands =
    hsubparser
        ( command "nar" (info (Nar <$> narOpts) (progDesc "Addresses per registry unit from the NAR (newest release downloaded unless --zip); recorded in the database when one is given"))
            <> command "odb" (info (Odb <$> footprintOpts) (progDesc "ODB v3 building footprints per unit, by CSD (preferred source; needs GDAL)"))
            <> command "manifest" (info (Manifest <$> strOption (long "out" <> metavar "DIR" <> value "./cad2027" <> help "Output folder (default ./cad2027)")) (progDesc "manifest.csv: per-unit counts from every step, for the registry sheet"))
            <> command "footprints" (info (Footprints <$> footprintOpts) (progDesc "Microsoft building footprints per unit (fallback source), clipped to the NAR bounding boxes in --out"))
            <> command "lidar" (info (Lidar <$> lidarOpts) (progDesc "HRDEM LiDAR tile index per unit from the STAC API, using the NAR bounding boxes in --out"))
            <> command "nar-compare" (info (NarCompare <$> compareOpts) (progDesc "Exit test: compare two NAR output folders unit by unit"))
            <> command "db" (info (hsubparser (command "setup" (info (pure DbSetup) (progDesc "Create schema cad, migrate owned tables, create SQL functions")))) (progDesc "Database"))
            <> command
                "registry"
                ( info
                    ( hsubparser
                        ( command "import" (info (pure RegistryImport) (progDesc "Insert or update units and their CSDs from the registry CSV"))
                            <> command "list" (info (pure RegistryList) (progDesc "Units with their latest NAR counts"))
                        )
                    )
                    (progDesc "Registry units in the database")
                )
        )

narOpts :: Parser NarOpts
narOpts =
    NarOpts
        <$> optional (strOption (long "zip" <> metavar "PATH" <> help "Local NAR release zip; default: download the newest release into <out>/raw"))
        <*> strOption (long "out" <> metavar "DIR" <> value "./cad2027" <> help "Output folder (default ./cad2027)")
        <*> optional (strOption (long "units" <> metavar "R001,R002" <> help "Registry IDs (default: all)"))
        <*> optional (strOption (long "prov" <> metavar "ON,QC" <> help "Provinces (default: those of the selected units)"))

footprintOpts :: Parser FootprintOpts
footprintOpts =
    FootprintOpts
        <$> strOption (long "out" <> metavar "DIR" <> value "./cad2027" <> help "Output folder with nar_stats.json (default ./cad2027)")
        <*> optional (strOption (long "units" <> metavar "R001,R002" <> help "Registry IDs (default: every unit with a NAR bounding box)"))
        <*> optional (strOption (long "prov" <> metavar "ON,QC" <> help "Provinces (default: those of the selected units)"))

lidarOpts :: Parser LidarOpts
lidarOpts =
    LidarOpts
        <$> strOption (long "out" <> metavar "DIR" <> value "./cad2027" <> help "Output folder with nar_stats.json (default ./cad2027)")
        <*> optional (strOption (long "units" <> metavar "R001,R002" <> help "Registry IDs (default: every unit with a NAR bounding box)"))
        <*> strOption (long "stac" <> metavar "URL" <> value stacSearchUrl <> help "STAC search endpoint")

compareOpts :: Parser CompareOpts
compareOpts =
    CompareOpts
        <$> strOption (long "ours" <> metavar "DIR" <> help "Output folder of cad-cli nar")
        <*> strOption (long "theirs" <> metavar "DIR" <> help "Output folder to compare against (the Python prototype's cad2027)")
        <*> strOption (long "units" <> metavar "R001,R002" <> help "Registry IDs to compare")
        <*> option auto (long "tolerance" <> metavar "DEG" <> value 1e-6 <> help "Coordinate tolerance in degrees (default 1e-6)")
        <*> optional (strOption (long "report" <> metavar "FILE" <> help "Report file (default <ours>/compare_report.txt)"))

loadUnits :: Global -> Maybe Text -> IO [Unit]
loadUnits g ids = do
    parsed <- readRegistryFile g.registry
    case parsed >>= selectUnits (fmap (map (\t -> RegistryId{text = t}) . splitIds) ids) of
        Left err -> die' ("registry: " <> tshow err)
        Right us -> pure us

withPool :: Global -> (ConnectionPool -> IO a) -> IO a
withPool g act = case g.database of
    Nothing -> die' "no database: pass --database or set CAD_DATABASE_URL"
    Just conn -> withDb (BC.pack conn) act >>= either (\e -> die' ("database: " <> e.message)) pure

runNarCommand :: Global -> NarOpts -> IO ()
runNarCommand g o = do
    units <- loadUnits g o.unitIds
    started <- getCurrentTime
    zipPath <- case o.zipFile of
        Just z -> pure z
        Nothing -> do
            http <- newHttp g.cache
            logMsg "looking for the newest NAR release"
            fetched <- fetchLatestNar http narBaseUrl (candidateReleases (utctDay started) 24) o.out
            case fetched of
                Left e -> die' ("NAR download: " <> tshow e)
                Right f -> logMsg ("NAR " <> f.release <> " at " <> T.pack f.zipLink) >> pure f.zipLink
    r <- runNar NarConfig{zipPath, outDir = o.out, units, provinces = splitIds <$> o.provs, logLine = logMsg}
    case r of
        Left err -> die' ("nar: " <> tshow err)
        Right s -> do
            logMsg
                ( "release " <> s.release <> ": " <> tshow (Map.size s.perUnit) <> " units, "
                    <> tshow s.locationsKept <> " target locations, "
                    <> tshow s.addressRowsRead <> " address rows read"
                )
            case g.database of
                Nothing -> pure ()
                Just _ -> withPool g $ \pool -> do
                    finished <- getCurrentTime
                    _ <- setupDb pool
                    rec <- runDb pool (recordNarRun started finished o.out units s)
                    case rec of
                        Left missing -> die' ("not recorded: run `cad-cli registry import` first; missing " <> T.intercalate "," missing)
                        Right _ -> logMsg "run recorded in the database"

runLidarCommand :: Global -> LidarOpts -> IO ()
runLidarCommand g o = do
    boxesE <- readNarBoxes o.lidarOut
    boxes <- either (\e -> die' ("lidar: " <> e)) pure boxesE
    allUnits <- loadUnits g o.lidarUnits
    let units = [(u, b) | u <- allUnits, Just b <- [Map.lookup u.registryId.text boxes]]
    started <- getCurrentTime
    http <- newHttp g.cache
    results <- mapM
        ( \(u, b) -> do
            r <- searchTiles http o.stac b
            case r of
                Left e -> logMsg ("lidar " <> u.registryId.text <> " " <> u.name <> ": " <> tshow e) >> pure Nothing
                Right tiles -> do
                    writeLidarIndex o.lidarOut u tiles
                    logMsg ("lidar " <> u.registryId.text <> " " <> u.name <> ": " <> tshow (length tiles) <> " tiles" <> (if null tiles then " (no coverage: satellite blocks)" else ""))
                    pure (Just (u, length tiles))
        )
        units
    let done = [x | Just x <- results]
    logMsg ("lidar: " <> tshow (length done) <> " of " <> tshow (length units) <> " units indexed")
    case g.database of
        Nothing -> pure ()
        Just _ -> withPool g $ \pool -> do
            finished <- getCurrentTime
            _ <- setupDb pool
            let rows = [OutputRow{unit = u, kind = "lidar_index", path = T.pack (o.lidarOut </> "units" </> unitDirName u </> "lidar_tiles.csv"), items = n} | (u, n) <- done]
            rec <- runDb pool (recordOutputs started finished "lidar" "hrdem" (T.pack (show (utctDay finished))) rows)
            either (\m -> die' ("not recorded; run `cad-cli registry import` first; missing " <> T.intercalate "," m)) (const (logMsg "run recorded in the database")) rec
    if length done == length units then pure () else exitFailure

runFootprintsCommand :: Global -> FootprintOpts -> IO ()
runFootprintsCommand g o = do
    boxes <- readNarBoxes o.fpOut >>= either (\e -> die' ("footprints: " <> e)) pure
    allUnits <- loadUnits g o.fpUnits
    let withBox = [(u, b) | u <- allUnits, Just b <- [Map.lookup u.registryId.text boxes]]
        provs = maybe (uniq [u.prov | (u, _) <- withBox]) splitIds o.fpProvs
    started <- getCurrentTime
    http <- newHttp g.cache
    done <- fmap concat . mapM
        ( \pv -> case msProvinceFile pv of
            Nothing -> logMsg ("footprints: no Microsoft file for " <> pv) >> pure []
            Just stem -> do
                zipPath <- localOrDownload http (o.fpOut </> "raw" </> T.unpack (footprintZipName stem)) (msBaseUrl <> stem <> ".zip")
                let pu = [(u, b) | (u, b) <- withBox, u.prov == pv]
                r <- runFootprints FootprintConfig{outDir = o.fpOut, province = pv, zipPath, units = pu, logLine = logMsg}
                case r of
                    Left e -> die' ("footprints " <> pv <> ": " <> tshow e)
                    Right counts -> pure [(u, Map.findWithDefault 0 u.registryId counts) | (u, _) <- pu]
        )
        $ provs
    case g.database of
        Nothing -> pure ()
        Just _ -> withPool g $ \pool -> do
            finished <- getCurrentTime
            _ <- setupDb pool
            let rows = [OutputRow{unit = u, kind = "footprints_microsoft", path = T.pack (o.fpOut </> "units" </> unitDirName u </> "footprints_microsoft.geojsonl"), items = n} | (u, n) <- done]
            rec <- runDb pool (recordOutputs started finished "footprints" "microsoft" "canadian-buildings-v2" rows)
            either (\m -> die' ("not recorded; run `cad-cli registry import` first; missing " <> T.intercalate "," m)) (const (logMsg "run recorded in the database")) rec
  where
    uniq = Map.keys . Map.fromList . map (\x -> (x, ()))

runOdbCommand :: Global -> FootprintOpts -> IO ()
runOdbCommand g o = do
    allUnits <- loadUnits g o.fpUnits
    let provs = maybe (Map.keys (Map.fromList [(u.prov, ()) | u <- allUnits])) splitIds o.fpProvs
    started <- getCurrentTime
    http <- newHttp g.cache
    done <- fmap concat . flip mapM provs $ \pv -> case odbFiles pv of
        [] -> logMsg ("odb: no ODB v3 file for " <> pv) >> pure []
        files -> do
            zips <- mapM (\f -> localOrDownload http (o.fpOut </> "raw" </> T.unpack f) (odbBaseUrl <> f)) files
            let pu = [u | u <- allUnits, u.prov == pv]
            r <- runOdb OdbConfig{outDir = o.fpOut, province = pv, zips, units = pu, logLine = logMsg}
            case r of
                Left e -> die' ("odb " <> pv <> ": " <> e)
                Right counts -> do
                    let none = [u.registryId.text | u <- pu, Map.findWithDefault 0 u.registryId counts == 0]
                    if null none then pure () else logMsg ("odb " <> pv <> ": no buildings for " <> T.intercalate "," none <> " (use the Microsoft fallback)")
                    pure [(u, Map.findWithDefault 0 u.registryId counts) | u <- pu]
    case g.database of
        Nothing -> pure ()
        Just _ -> withPool g $ \pool -> do
            finished <- getCurrentTime
            _ <- setupDb pool
            let rows = [OutputRow{unit = u, kind = "footprints_odb", path = T.pack (o.fpOut </> "units" </> unitDirName u </> "footprints_odb.geojsonl"), items = n} | (u, n) <- done]
            rec <- runDb pool (recordOutputs started finished "odb" "odb" "v3" rows)
            either (\m -> die' ("not recorded; run `cad-cli registry import` first; missing " <> T.intercalate "," m)) (const (logMsg "run recorded in the database")) rec

{- | A file already at the local path (as the prototype leaves it) wins; otherwise
download through the cache and link it there.
-}
localOrDownload :: Http -> FilePath -> Text -> IO FilePath
localOrDownload http local url = do
    have <- doesFileExist local
    size <- if have then getFileSize local else pure 0
    if size > 0
        then logMsg ("using " <> T.pack local) >> pure local
        else do
            logMsg ("downloading " <> url)
            r <- download http url
            case r of
                Left e -> die' ("download: " <> tshow e)
                Right f -> do
                    createDirectoryIfMissing True (takeDirectory local)
                    whenM (doesPathExist local) (removeFile local)
                    target <- makeAbsolute f.path
                    createFileLink target local
                    pure local
  where
    whenM c a = c >>= \b -> if b then a else pure ()

runCompareCommand :: Global -> CompareOpts -> IO ()
runCompareCommand g o = do
    units <- loadUnits g (Just o.unitList)
    rep <- compareOutputs o.tol o.ours o.theirs units
    let (txt, ok) = renderReport rep
        path = fromMaybe (o.ours </> "compare_report.txt") o.report
    BS.writeFile path (encodeUtf8 txt)
    TIO.hPutStr stderr txt
    logMsg ("report written to " <> T.pack path)
    if ok then pure () else exitFailure

registryImport :: Global -> IO ()
registryImport g = do
    units <- loadUnits g Nothing
    withPool g $ \pool -> do
        _ <- setupDb pool
        now <- getCurrentTime
        s <- runDb pool (importUnits now units)
        logMsg ("registry: " <> tshow s.inserted <> " inserted, " <> tshow s.updated <> " updated, " <> tshow s.csds <> " CSDs")

registryList :: ConnectionPool -> IO ()
registryList pool = do
    _ <- setupDb pool
    us <- runDb pool listUnits
    latest <- runDb pool latestNar
    let byId = Map.fromList [(r.registryId, r) | r <- latest]
    TIO.putStrLn "registry_id\tunit\tprov\twave\tcsds\tnar_release\tnar_addresses\tnar_buildings"
    mapM_
        ( \u ->
            let n = Map.lookup u.registryId.text byId
             in TIO.putStrLn
                    ( T.intercalate
                        "\t"
                        [ u.registryId.text
                        , u.name
                        , u.prov
                        , u.wave
                        , tshow (length u.csdCodes)
                        , maybe "" (.release) n
                        , maybe "" (tshow . (.addresses)) n
                        , maybe "" (tshow . (.locations)) n
                        ]
                    )
        )
        us

splitIds :: Text -> [Text]
splitIds = filter (not . T.null) . map (T.toUpper . T.strip) . T.splitOn ","

tshow :: (Show a) => a -> Text
tshow = T.pack . show

logMsg :: Text -> IO ()
logMsg msg = do
    now <- getCurrentTime
    TIO.hPutStrLn stderr (T.pack (formatTime defaultTimeLocale "%H:%M:%S" now) <> " " <> msg)
    hFlush stderr

die' :: Text -> IO a
die' msg = logMsg msg >> exitFailure
