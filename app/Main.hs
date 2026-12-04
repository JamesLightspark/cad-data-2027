-- | @cad-cli@: command-line entry point for data gathering.
module Main (main) where

import CadData.Db (DbError (..), runDb, setupDb, withDb)
import CadData.Db.Conditioning (NarLatest (..), latestNar)
import CadData.Db.Nar (recordNarRun)
import CadData.Db.Registry (ImportSummary (..), importUnits, listUnits)
import CadData.Registry.Parse (readRegistryFile, selectUnits)
import CadData.Registry.Types (RegistryId (..), Unit (..))
import CadData.Source.Nar.Compare (compareOutputs, renderReport)
import CadData.Source.Nar.Ingest (NarConfig (..), runNar)
import CadData.Source.Nar.Types (NarSummary (..))
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Text.IO qualified as TIO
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
import System.FilePath ((</>))
import System.IO (hFlush, hSetEncoding, stderr, stdout, utf8)

data Global = Global
    { database :: Maybe String
    , registry :: FilePath
    }

data NarOpts = NarOpts
    { zipFile :: FilePath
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

data Command
    = Nar NarOpts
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
        NarCompare o -> runCompareCommand g' o
        DbSetup -> withPool g' $ \pool -> setupDb pool >>= \applied -> logMsg ("database ready; " <> tshow (length applied) <> " migration statements applied")
        RegistryImport -> registryImport g'
        RegistryList -> withPool g' registryList

globalOpts :: Parser Global
globalOpts =
    Global
        <$> optional (strOption (long "database" <> metavar "CONNINFO" <> help "PostgreSQL connection string (default: $CAD_DATABASE_URL)"))
        <*> strOption (long "registry" <> metavar "CSV" <> value "config/units.csv" <> help "Registry units (default config/units.csv)")

commands :: Parser Command
commands =
    hsubparser
        ( command "nar" (info (Nar <$> narOpts) (progDesc "Addresses per registry unit from a local NAR release zip; recorded in the database when one is given"))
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
        <$> strOption (long "zip" <> metavar "PATH" <> help "NAR release zip, for example raw/NAR_202606.zip")
        <*> strOption (long "out" <> metavar "DIR" <> value "./cad2027" <> help "Output folder (default ./cad2027)")
        <*> optional (strOption (long "units" <> metavar "R001,R002" <> help "Registry IDs (default: all)"))
        <*> optional (strOption (long "prov" <> metavar "ON,QC" <> help "Provinces (default: those of the selected units)"))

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
    r <- runNar NarConfig{zipPath = o.zipFile, outDir = o.out, units, provinces = splitIds <$> o.provs, logLine = logMsg}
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
