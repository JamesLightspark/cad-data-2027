-- | @cad-cli@: command-line entry point. Steps run through "CadData.Commands",
-- the same code the job workers and the API use.
module Main (main) where

import CadData.Commands (Env (..), StepKind (..), StepRequest (..), runStep, stepRequest)
import CadData.Db (DbError (..), runDb, setupDb, withDb)
import CadData.Db.Conditioning (NarLatest (..), latestNar)
import CadData.Db.Registry (ImportSummary (..), importUnits, listUnits)
import CadData.Jobs (JobView (..), enqueue, listJobs, newRunning, requeueRunning, runWorkers)
import CadData.Registry.Parse (readRegistryFile, selectUnits)
import CadData.Registry.Types (RegistryId (..), Unit (..))
import CadData.Server (App (..))
import CadData.Source.Nar.Compare (compareOutputs, renderReport)
import Control.Concurrent.Async (concurrently_)
import Data.Aeson (FromJSON (..), withObject, (.!=), (.:?))
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import GHC.IO.Encoding (setFileSystemEncoding, setForeignEncoding)
import Data.Text.IO qualified as TIO
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.Yaml (decodeFileEither, prettyPrintParseException)
import Database.Persist.Sql (ConnectionPool)
import Network.Wai.Handler.Warp (run)
import Options.Applicative
    ( Parser
    , auto
    , command
    , execParser
    , flag
    , fullDesc
    , help
    , helper
    , hsubparser
    , info
    , long
    , many
    , metavar
    , option
    , optional
    , progDesc
    , strOption
    , value
    , (<**>)
    )
import System.Directory (doesFileExist)
import System.Environment (lookupEnv)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hFlush, hSetEncoding, stderr, stdout, utf8)
import Yesod.Core (toWaiApp)

data Global = Global
    { database :: Maybe String
    , registry :: FilePath
    , cache :: FilePath
    }

data StepOpts = StepOpts
    { out :: FilePath
    , unitIds :: Maybe Text
    , provs :: Maybe Text
    , zipFile :: Maybe FilePath
    , minAuditsOpt :: Maybe Int
    , maxDistOpt :: Maybe Double
    , extractOpts :: [FilePath]
    }

data CompareOpts = CompareOpts
    { ours :: FilePath
    , theirs :: FilePath
    , unitList :: Text
    , tol :: Double
    , report :: Maybe FilePath
    }

-- | @config/settings.yml@ (all keys optional); command-line flags win.
data Settings = Settings
    { port :: Int
    , workers :: Int
    , outDir :: FilePath
    , webDir :: FilePath
    }

instance FromJSON Settings where
    parseJSON = withObject "settings" $ \o ->
        Settings
            <$> o .:? "port" .!= 3000
            <*> o .:? "workers" .!= 2
            <*> o .:? "out" .!= "data/cad2027"
            <*> o .:? "web" .!= "web/dist"

data ServeOpts = ServeOpts
    { settingsFile :: FilePath
    , portOpt :: Maybe Int
    , workersOpt :: Maybe Int
    , outOpt :: Maybe FilePath
    }

data Command
    = Step StepKind StepOpts
    | NarCompare CompareOpts
    | DbSetup
    | RegistryImport
    | RegistryList
    | JobsEnqueue StepKind StepOpts
    | JobsList
    | JobsWork Int Bool
    | Serve ServeOpts

main :: IO ()
main = do
    -- Unit names include accents (Québec, Lévis): never depend on the locale.
    -- File names (Montréal, Québec City) and console output are UTF-8 whatever the locale.
    setFileSystemEncoding utf8
    setForeignEncoding utf8
    mapM_ (`hSetEncoding` utf8) [stdout, stderr]
    (g, cmd) <- execParser (info (((,) <$> globalOpts <*> commands) <**> helper) (fullDesc <> progDesc "HomeIQ Canada-wide data gathering"))
    envDb <- lookupEnv "CAD_DATABASE_URL"
    let g' = g{database = maybe envDb Just g.database}
    case cmd of
        Step k o -> runStepCommand g' k o
        NarCompare o -> runCompareCommand g' o
        DbSetup -> withPool g' $ \_ -> logMsg "database ready"
        RegistryImport -> registryImport g'
        RegistryList -> withPool g' registryList
        JobsEnqueue k o -> withPool g' $ \pool -> do
            now <- getCurrentTime
            i <- runDb pool (enqueue now (toRequest k o))
            logMsg ("queued job " <> tshow i)
        JobsList -> withPool g' $ \pool -> runDb pool (listJobs 50) >>= mapM_ (TIO.putStrLn . jobLine)
        JobsWork n drain -> withPool g' $ \pool -> do
            requeued <- runDb pool requeueRunning
            if requeued > 0 then logMsg ("requeued " <> tshow requeued <> " interrupted jobs") else pure ()
            running <- newRunning
            runWorkers (envFor g' (Just pool)) pool running n drain
        Serve o -> serve g' o

globalOpts :: Parser Global
globalOpts =
    Global
        <$> optional (strOption (long "database" <> metavar "CONNINFO" <> help "PostgreSQL connection string (default: $CAD_DATABASE_URL)"))
        <*> strOption (long "registry" <> metavar "CSV" <> value "config/units.csv" <> help "Registry units (default config/units.csv)")
        <*> strOption (long "cache" <> metavar "DIR" <> value "data/cache" <> help "Download cache (default data/cache)")

-- | Steps that also record their run in the database (the others write stats files under --out).
recorded :: StepKind -> String
recorded k
    | k `elem` [StepNar, StepOdb, StepFootprints, StepLidar] = "; recorded in the database when one is given"
    | otherwise = ""

steps :: [(String, StepKind, String)]
steps =
    [ ("nar", StepNar, "Phase 1: addresses per registry unit from the NAR (newest release downloaded unless --zip)")
    , ("locations", StepLocations, "Phase 2 (Address_ProcessLocations): distances to the nearest 5 address locations")
    , ("odb", StepOdb, "ODB v3 building footprints per unit, by CSD (preferred source; needs GDAL)")
    , ("footprints", StepFootprints, "Microsoft building footprints per unit (fallback), clipped to the NAR boxes in --out")
    , ("match", StepMatch, "Phase 3 (Building_CompareLocations, Building_MatchAddressToBuild): addresses to footprints")
    , ("lidar-blocks", StepLidarBlocks, "Phases 4-5 (Lidar_GenerateSatBlocks, LiDAR_MatchingBlocks): request blocks <= 500 km2 and address coverage")
    , ("lidar", StepLidar, "HRDEM LiDAR tile index per unit from the STAC API, using the NAR boxes in --out")
    , ("energuide", StepEnerguide, "Phase 7 (Audit_GatherFSA): EnerGuide open-data training audits by FSA, widened to --min-audits")
    , ("manifest", StepManifest, "manifest.csv: per-unit counts from every step, for the registry sheet")
    , ("audit-match", StepAuditMatch, "Phase 7 (Audit_GatherMatch): address-level EnerGuide audits (held extract, --extract) matched to NAR addresses")
    , ("pipeline", StepPipeline, "Every data step in order: nar, locations, odb, footprints (where ODB is empty), match, lidar-blocks, lidar, energuide, manifest")
    ]

commands :: Parser Command
commands =
    hsubparser
        ( foldMap (\(n, k, d) -> command n (info (Step k <$> stepOpts) (progDesc (d <> recorded k)))) steps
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
            <> command
                "jobs"
                ( info
                    ( hsubparser
                        ( command "enqueue" (info (hsubparser (foldMap (\(n, k, d) -> command n (info (JobsEnqueue k <$> stepOpts) (progDesc d))) steps)) (progDesc "Queue a step as a job"))
                            <> command "list" (info (pure JobsList) (progDesc "Latest 50 jobs"))
                            <> command
                                "work"
                                ( info
                                    ( JobsWork
                                        <$> option auto (long "workers" <> metavar "N" <> value 2 <> help "Concurrent workers (default 2)")
                                        <*> flag False True (long "drain" <> help "Stop when the queue is empty")
                                    )
                                    (progDesc "Run queued jobs")
                                )
                        )
                    )
                    (progDesc "Durable job queue (database)")
                )
            <> command "serve" (info (Serve <$> serveOpts) (progDesc "JSON API and job workers (needs a database)"))
        )

stepOpts :: Parser StepOpts
stepOpts =
    StepOpts
        <$> strOption (long "out" <> metavar "DIR" <> value "./cad2027" <> help "Output folder (default ./cad2027)")
        <*> optional (strOption (long "units" <> metavar "R001,R002" <> help "Registry IDs (default: all)"))
        <*> optional (strOption (long "prov" <> metavar "ON,QC" <> help "Provinces (default: those of the selected units)"))
        <*> optional (strOption (long "zip" <> metavar "PATH" <> help "nar only: local NAR release zip instead of downloading"))
        <*> optional (option auto (long "min-audits" <> metavar "N" <> help "energuide only: widen the FSA search to N evaluations (default 2500)"))
        <*> optional (option auto (long "max-distance" <> metavar "M" <> help "match only: farthest footprint in metres (default 30)"))
        <*> many (strOption (long "extract" <> metavar "CSV" <> help "audit-match only: address-level EnerGuide CSV, repeatable (default <out>/private/energuide_extract/*.csv)"))

compareOpts :: Parser CompareOpts
compareOpts =
    CompareOpts
        <$> strOption (long "ours" <> metavar "DIR" <> help "Output folder of cad-cli nar")
        <*> strOption (long "theirs" <> metavar "DIR" <> help "Output folder to compare against (the Python prototype's cad2027)")
        <*> strOption (long "units" <> metavar "R001,R002" <> help "Registry IDs to compare")
        <*> option auto (long "tolerance" <> metavar "DEG" <> value 1e-6 <> help "Coordinate tolerance in degrees (default 1e-6)")
        <*> optional (strOption (long "report" <> metavar "FILE" <> help "Report file (default <ours>/compare_report.txt)"))

serveOpts :: Parser ServeOpts
serveOpts =
    ServeOpts
        <$> strOption (long "settings" <> metavar "YAML" <> value "config/settings.yml" <> help "Settings file (default config/settings.yml; optional)")
        <*> optional (option auto (long "port" <> metavar "PORT" <> help "HTTP port (settings: port, default 3000)"))
        <*> optional (option auto (long "workers" <> metavar "N" <> help "Job workers (settings: workers, default 2)"))
        <*> optional (strOption (long "out" <> metavar "DIR" <> help "Output folder for the manifest (settings: out)"))

toRequest :: StepKind -> StepOpts -> StepRequest
toRequest k o = (stepRequest k o.out){units = splitIds <$> o.unitIds, provinces = splitIds <$> o.provs, zipFile = o.zipFile, minAudits = o.minAuditsOpt, maxDistanceM = o.maxDistOpt, extracts = if null o.extractOpts then Nothing else Just o.extractOpts}

envFor :: Global -> Maybe ConnectionPool -> Env
envFor g p = Env{registryPath = g.registry, cacheDir = g.cache, pool = p, logLine = logMsg}

withPool :: Global -> (ConnectionPool -> IO a) -> IO a
withPool g act = case g.database of
    Nothing -> die' "no database: pass --database or set CAD_DATABASE_URL"
    Just conn -> withDb (BC.pack conn) (\p -> setupDb p >> act p) >>= either (\e -> die' ("database: " <> e.message)) pure

runStepCommand :: Global -> StepKind -> StepOpts -> IO ()
runStepCommand g k o = case g.database of
    Nothing -> go Nothing
    Just _ -> withPool g (go . Just)
  where
    go p = runStep (envFor g p) (toRequest k o) >>= either die' logMsg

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

loadUnits :: Global -> Maybe Text -> IO [Unit]
loadUnits g ids = do
    parsed <- readRegistryFile g.registry
    case parsed >>= selectUnits (fmap (map (\t -> RegistryId{text = t}) . splitIds) ids) of
        Left err -> die' ("registry: " <> tshow err)
        Right us -> pure us

registryImport :: Global -> IO ()
registryImport g = do
    units <- loadUnits g Nothing
    withPool g $ \pool -> do
        now <- getCurrentTime
        s <- runDb pool (importUnits now units)
        logMsg ("registry: " <> tshow s.inserted <> " inserted, " <> tshow s.updated <> " updated, " <> tshow s.csds <> " CSDs")

registryList :: ConnectionPool -> IO ()
registryList pool = do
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

jobLine :: JobView -> Text
jobLine j = T.intercalate "\t" [tshow j.jobId, j.kind, j.status, tshow j.attempts, tshow j.createdAt, fromMaybe "" j.result, fromMaybe "" j.lastError]

serve :: Global -> ServeOpts -> IO ()
serve g o = do
    exists <- doesFileExist o.settingsFile
    s <-
        if exists
            then decodeFileEither o.settingsFile >>= either (\e -> die' (T.pack (o.settingsFile <> ": " <> prettyPrintParseException e))) pure
            else pure Settings{port = 3000, workers = 2, outDir = "data/cad2027", webDir = "web/dist"}
    let p = fromMaybe s.port o.portOpt
        n = fromMaybe s.workers o.workersOpt
        dir = fromMaybe s.outDir o.outOpt
    withPool g $ \pool -> do
        requeued <- runDb pool requeueRunning
        if requeued > 0 then logMsg ("requeued " <> tshow requeued <> " interrupted jobs") else pure ()
        running <- newRunning
        let env = envFor g (Just pool)
        hasWeb <- doesFileExist (s.webDir </> "index.html")
        app <- toWaiApp App{appPool = pool, appEnv = env, appOut = dir, appRunning = running, appWeb = if hasWeb then Just s.webDir else Nothing}
        logMsg ("serving on port " <> tshow p <> " with " <> tshow n <> " workers; output folder " <> T.pack dir <> (if hasWeb then "; status page at /" else "; no status page (build web/ with npm run build)"))
        concurrently_ (run p app) (runWorkers env pool running n False)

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
