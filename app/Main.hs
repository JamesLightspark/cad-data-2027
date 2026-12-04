-- | @cad-cli@: command-line entry point for data gathering.
module Main (main) where

import CadData.Registry.Parse (readRegistryFile, selectUnits)
import CadData.Registry.Types (RegistryId (..))
import CadData.Source.Nar.Ingest (NarConfig (..), runNar)
import CadData.Source.Nar.Types (NarSummary (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Options.Applicative
    ( Parser
    , command
    , execParser
    , fullDesc
    , help
    , helper
    , info
    , long
    , metavar
    , optional
    , progDesc
    , strOption
    , subparser
    , value
    , (<**>)
    )
import System.Exit (exitFailure)
import System.IO (hFlush, stderr)

data NarOpts = NarOpts
    { zipFile :: FilePath
    , out :: FilePath
    , registry :: FilePath
    , unitIds :: Maybe Text
    , provs :: Maybe Text
    }

newtype Command = Nar NarOpts

main :: IO ()
main = do
    cmd <- execParser (info (commands <**> helper) (fullDesc <> progDesc "HomeIQ Canada-wide data gathering"))
    case cmd of
        Nar o -> runNarCommand o

commands :: Parser Command
commands =
    subparser
        ( command "nar" (info (Nar <$> narOpts <**> helper) (progDesc "Addresses per registry unit from a local NAR release zip"))
        )

narOpts :: Parser NarOpts
narOpts =
    NarOpts
        <$> strOption (long "zip" <> metavar "PATH" <> help "NAR release zip, for example raw/NAR_202606.zip")
        <*> strOption (long "out" <> metavar "DIR" <> value "./cad2027" <> help "Output folder (default ./cad2027)")
        <*> strOption (long "registry" <> metavar "CSV" <> value "config/units.csv" <> help "Registry units (default config/units.csv)")
        <*> optional (strOption (long "units" <> metavar "R001,R002" <> help "Registry IDs (default: all)"))
        <*> optional (strOption (long "prov" <> metavar "ON,QC" <> help "Provinces (default: those of the selected units)"))

runNarCommand :: NarOpts -> IO ()
runNarCommand o = do
    parsed <- readRegistryFile o.registry
    let ids = fmap (map (\t -> RegistryId{text = t}) . splitList) o.unitIds
    case parsed >>= selectUnits ids of
        Left err -> die' ("registry: " <> T.pack (show err))
        Right units -> do
            r <-
                runNar
                    NarConfig
                        { zipPath = o.zipFile
                        , outDir = o.out
                        , units
                        , provinces = splitList <$> o.provs
                        , logLine = logMsg
                        }
            case r of
                Left err -> die' ("nar: " <> T.pack (show err))
                Right s ->
                    logMsg
                        ( "release " <> s.release <> ": " <> T.pack (show (length s.perUnit)) <> " units, "
                            <> T.pack (show s.locationsKept) <> " target locations, "
                            <> T.pack (show s.addressRowsRead) <> " address rows read"
                        )
  where
    splitList = filter (not . T.null) . map (T.toUpper . T.strip) . T.splitOn ","

logMsg :: Text -> IO ()
logMsg msg = do
    now <- getCurrentTime
    TIO.hPutStrLn stderr (T.pack (formatTime defaultTimeLocale "%H:%M:%S" now) <> " " <> msg)
    hFlush stderr

die' :: Text -> IO a
die' msg = logMsg msg >> exitFailure
