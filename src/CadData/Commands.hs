{- | The data-gathering steps as library functions, shared by @cad-cli@, the job
worker and the HTTP API, so all three run exactly the same code.

A 'StepRequest' (also a job payload, as JSON) names the step, the output folder
and optional unit and province filters. 'runStep' runs it, records the run in
the database when the 'Env' has one, and returns a one-line summary or an error.
-}
module CadData.Commands
    ( Env (..)
    , StepKind (..)
    , StepRequest (..)
    , kindName
    , runStep
    , stepRequest
    ) where

import CadData.Db (runDb)
import CadData.Db.Nar (recordNarRun)
import CadData.Db.Outputs (OutputRow (..), recordOutputs)
import CadData.Http (CachedFile (..), Http, download, newHttp)
import CadData.Manifest (writeManifest)
import CadData.Phase.Address (LocationSummary (..), locationStats)
import CadData.Phase.Audit (AuditStats (..), energuideFiles, energuideResourceUrl, runGather)
import CadData.Phase.AuditMatch (AuditMatchStats (..), matchAudits)
import CadData.Phase.Building (MatchConfig (..), MatchStats (..), matchUnit)
import CadData.Phase.Lidar (BlockPlan (..), generateBlocks, matchBlocks, readBlocks, unitLatLon, writeBlocks)
import CadData.Registry.Parse (readRegistryFile, selectUnits, unitDirName)
import CadData.Registry.Types (RegistryId (..), Unit (..))
import CadData.Source.Lidar (readNarBoxes, searchTiles, stacSearchUrl, writeLidarIndex)
import CadData.Source.Microsoft (FootprintConfig (..), footprintZipName, msBaseUrl, msProvinceFile, runFootprints)
import CadData.Source.Nar.Ingest (NarConfig (..), runNar)
import CadData.Source.Nar.Release (FetchedRelease (..), candidateReleases, fetchLatestNar, narBaseUrl)
import CadData.Source.Nar.Types (NarSummary (..), UnitStats (..))
import CadData.Source.Odb (OdbConfig (..), odbBaseUrl, odbFiles, runOdb)
import CadData.Stats (mergeUnitStats)
import Control.Exception (IOException, try)
import Control.Monad (foldM, forM, forM_, unless, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE, withExceptT)
import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), eitherDecodeStrict', object, withObject, withText, (.:), (.:?), (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString qualified as BS
import Data.List qualified as L
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime, getCurrentTime, utctDay)
import Database.Persist.Sql (ConnectionPool)
import System.Directory (createDirectoryIfMissing, createFileLink, doesFileExist, doesPathExist, getFileSize, listDirectory, makeAbsolute, removeFile)
import System.FilePath (takeDirectory, takeExtension, (</>))

data Env = Env
    { registryPath :: !FilePath
    , cacheDir :: !FilePath
    , pool :: !(Maybe ConnectionPool)
    -- ^ Runs are recorded when present (schema already set up).
    , logLine :: !(Text -> IO ())
    }

data StepKind
    = StepNar
    | StepLocations
    | StepOdb
    | StepFootprints
    | StepMatch
    | StepLidarBlocks
    | StepLidar
    | StepEnerguide
    | StepAuditMatch
    | StepManifest
    | StepPipeline
    deriving stock (Bounded, Enum, Eq, Show)

kindName :: StepKind -> Text
kindName k = case k of
    StepNar -> "nar"
    StepLocations -> "locations"
    StepMatch -> "match"
    StepLidarBlocks -> "lidar-blocks"
    StepEnerguide -> "energuide"
    StepAuditMatch -> "audit-match"
    StepOdb -> "odb"
    StepFootprints -> "footprints"
    StepLidar -> "lidar"
    StepManifest -> "manifest"
    StepPipeline -> "pipeline"

instance ToJSON StepKind where
    toJSON = toJSON . kindName

instance FromJSON StepKind where
    parseJSON = withText "step" $ \t -> case [k | k <- [minBound .. maxBound], kindName k == t] of
        k : _ -> pure k
        [] -> fail ("unknown step " <> T.unpack t)

data StepRequest = StepRequest
    { step :: !StepKind
    , out :: !FilePath
    , units :: !(Maybe [Text])
    , provinces :: !(Maybe [Text])
    , zipFile :: !(Maybe FilePath)
    -- ^ NAR only: a local release zip instead of downloading.
    , minAudits :: !(Maybe Int)
    -- ^ energuide only: widen the FSA search until this many evaluations (default 2,500).
    , maxDistanceM :: !(Maybe Double)
    -- ^ match only: farthest footprint, metres (default 30).
    , extracts :: !(Maybe [FilePath])
    -- ^ audit-match only: address-level EnerGuide CSVs (default: every .csv in @<out>/private/energuide_extract@).
    }
    deriving stock (Eq, Show)

stepRequest :: StepKind -> FilePath -> StepRequest
stepRequest k o = StepRequest{step = k, out = o, units = Nothing, provinces = Nothing, zipFile = Nothing, minAudits = Nothing, maxDistanceM = Nothing, extracts = Nothing}

instance ToJSON StepRequest where
    toJSON r = object ["step" .= r.step, "out" .= r.out, "units" .= r.units, "provinces" .= r.provinces, "zip" .= r.zipFile, "min_audits" .= r.minAudits, "max_distance_m" .= r.maxDistanceM, "extracts" .= r.extracts]

instance FromJSON StepRequest where
    parseJSON = withObject "StepRequest" $ \o ->
        StepRequest
            <$> o .: "step"
            <*> o .: "out"
            <*> o .:? "units"
            <*> o .:? "provinces"
            <*> o .:? "zip"
            <*> o .:? "min_audits"
            <*> o .:? "max_distance_m"
            <*> o .:? "extracts"

type Step = ExceptT Text IO

-- | Run one step; the summary is one line for logs, job records and API answers.
runStep :: Env -> StepRequest -> IO (Either Text Text)
runStep env r = do
    -- A file error inside a step fails that step, never the caller (the pipeline continues).
    res <- try (runStep' env r)
    pure $ case res of
        Left (e :: IOException) -> Left (kindName r.step <> ": " <> T.pack (show e))
        Right v -> v

runStep' :: Env -> StepRequest -> IO (Either Text Text)
runStep' env r = runExceptT $ case r.step of
    StepNar -> narStep env r
    StepOdb -> odbStep env r
    StepFootprints -> footprintsStep env r
    StepLidar -> lidarStep env r
    StepLocations -> locationsStep env r
    StepMatch -> matchStep env r
    StepLidarBlocks -> lidarBlocksStep env r
    StepEnerguide -> energuideStep env r
    StepAuditMatch -> auditMatchStep env r
    StepManifest -> do
        us <- loadUnits env Nothing
        p <- liftIO (writeManifest r.out us)
        pure ("wrote " <> T.pack p)
    StepPipeline -> pipelineStep env r

loadUnits :: Env -> Maybe [Text] -> Step [Unit]
loadUnits env ids = do
    parsed <- liftIO (readRegistryFile env.registryPath)
    withExceptT (("registry: " <>) . T.pack . show) . ExceptT . pure $
        parsed >>= selectUnits (fmap (map (\t -> RegistryId{text = T.toUpper (T.strip t)})) ids)

provinceList :: Maybe [Text] -> [Unit] -> [Text]
provinceList given us = maybe (Map.keys (Map.fromList [(u.prov, ()) | u <- us])) (map (T.toUpper . T.strip)) given

missingUnits :: [Text] -> Text
missingUnits m = "not recorded: run `cad-cli registry import` first; missing " <> T.intercalate "," m

narStep :: Env -> StepRequest -> Step Text
narStep env r = do
    us <- loadUnits env r.units
    started <- liftIO getCurrentTime
    zipPath <- case r.zipFile of
        Just z -> pure z
        Nothing -> do
            http <- liftIO (newHttp env.cacheDir)
            liftIO (env.logLine "looking for the newest NAR release")
            f <- withExceptT (("NAR download: " <>) . T.pack . show) . ExceptT $ fetchLatestNar http narBaseUrl (candidateReleases (utctDay started) 24) r.out
            liftIO (env.logLine ("NAR " <> f.release <> " at " <> T.pack f.zipLink))
            pure f.zipLink
    s <- withExceptT (("nar: " <>) . T.pack . show) . ExceptT $ runNar NarConfig{zipPath, outDir = r.out, units = us, provinces = r.provinces, logLine = env.logLine}
    case env.pool of
        Nothing -> pure ()
        Just p -> do
            finished <- liftIO getCurrentTime
            rec <- liftIO (runDb p (recordNarRun started finished r.out us s))
            either (throwE . missingUnits) (const (pure ())) rec
    pure ("nar " <> s.release <> ": " <> tshow (Map.size s.perUnit) <> " units, " <> tshow (sum [x.addresses | x <- Map.elems s.perUnit]) <> " addresses")

odbStep :: Env -> StepRequest -> Step Text
odbStep env r = do
    us <- loadUnits env r.units
    started <- liftIO getCurrentTime
    http <- liftIO (newHttp env.cacheDir)
    done <- fmap concat . forM (provinceList r.provinces us) $ \pv -> case odbFiles pv of
        [] -> liftIO (env.logLine ("odb: no ODB v3 file for " <> pv)) >> pure []
        files -> do
            zips <- forM files $ \f -> localOrDownload env http (r.out </> "raw" </> T.unpack f) (odbBaseUrl <> f)
            let pu = [u | u <- us, u.prov == pv]
            counts <- withExceptT (("odb " <> pv <> ": ") <>) . ExceptT $ runOdb OdbConfig{outDir = r.out, province = pv, zips, units = pu, logLine = env.logLine}
            let none = [u.registryId.text | u <- pu, Map.findWithDefault 0 u.registryId counts == 0]
            unless (null none) $ liftIO (env.logLine ("odb " <> pv <> ": no buildings for " <> T.intercalate "," none <> " (use the Microsoft fallback)"))
            pure [(u, Map.findWithDefault 0 u.registryId counts) | u <- pu]
    recordRows env started "odb" "odb" "v3" [OutputRow{unit = u, kind = "footprints_odb", path = T.pack (r.out </> "units" </> unitDirName u </> "footprints_odb.geojsonl"), items = n} | (u, n) <- done]
    pure ("odb: " <> tshow (length done) <> " units, " <> tshow (sum (map snd done)) <> " buildings")

footprintsStep :: Env -> StepRequest -> Step Text
footprintsStep env r = do
    boxes <- withExceptT ("footprints: " <>) . ExceptT $ readNarBoxes r.out
    us <- loadUnits env r.units
    let withBox = [(u, b) | u <- us, Just b <- [Map.lookup u.registryId.text boxes]]
    started <- liftIO getCurrentTime
    http <- liftIO (newHttp env.cacheDir)
    done <- fmap concat . forM (provinceList r.provinces (map fst withBox)) $ \pv -> case msProvinceFile pv of
        Nothing -> liftIO (env.logLine ("footprints: no Microsoft file for " <> pv)) >> pure []
        Just stem -> do
            zipPath <- localOrDownload env http (r.out </> "raw" </> T.unpack (footprintZipName stem)) (msBaseUrl <> stem <> ".zip")
            let pu = [(u, b) | (u, b) <- withBox, u.prov == pv]
            counts <- withExceptT (("footprints " <> pv <> ": ") <>) . withExceptT (T.pack . show) . ExceptT $ runFootprints FootprintConfig{outDir = r.out, province = pv, zipPath, units = pu, logLine = env.logLine}
            pure [(u, Map.findWithDefault 0 u.registryId counts) | (u, _) <- pu]
    recordRows env started "footprints" "microsoft" "canadian-buildings-v2" [OutputRow{unit = u, kind = "footprints_microsoft", path = T.pack (r.out </> "units" </> unitDirName u </> "footprints_microsoft.geojsonl"), items = n} | (u, n) <- done]
    pure ("footprints: " <> tshow (length done) <> " units, " <> tshow (sum (map snd done)) <> " buildings")

lidarStep :: Env -> StepRequest -> Step Text
lidarStep env r = do
    boxes <- withExceptT ("lidar: " <>) . ExceptT $ readNarBoxes r.out
    us <- loadUnits env r.units
    let targets = [(u, b) | u <- us, Just b <- [Map.lookup u.registryId.text boxes]]
    started <- liftIO getCurrentTime
    http <- liftIO (newHttp env.cacheDir)
    results <- forM targets $ \(u, b) -> do
        res <- liftIO (searchTiles http stacSearchUrl b)
        case res of
            Left e -> do
                let msg = u.registryId.text <> " " <> u.name <> ": " <> tshow e
                liftIO (env.logLine ("lidar " <> msg))
                pure (Left msg)
            Right tiles -> do
                liftIO (writeLidarIndex r.out u tiles)
                liftIO (env.logLine ("lidar " <> u.registryId.text <> " " <> u.name <> ": " <> tshow (length tiles) <> " tiles" <> (if null tiles then " (no coverage: satellite blocks)" else "")))
                pure (Right (u, length tiles))
    let done = [x | Right x <- results]
        failures = [m | Left m <- results]
    finished <- liftIO getCurrentTime
    recordRows env started "lidar" "hrdem" (T.pack (show (utctDay finished))) [OutputRow{unit = u, kind = "lidar_index", path = T.pack (r.out </> "units" </> unitDirName u </> "lidar_tiles.csv"), items = n} | (u, n) <- done]
    case failures of
        first : _ -> throwE ("lidar: " <> tshow (length failures) <> " of " <> tshow (length targets) <> " units failed; first: " <> first)
        [] -> pure ()
    pure ("lidar: " <> tshow (length done) <> " units indexed, " <> tshow (length [() | (_, 0) <- done]) <> " without coverage")

-- Steps on each unit's NAR output: one failed unit is logged and skipped, never stops the others.
perUnit :: Env -> StepRequest -> Text -> (Unit -> IO (Either Text a)) -> (Unit -> a -> (Text, Value)) -> Step [(Unit, a)]
perUnit env r statsFile act toStat = do
    us <- loadUnits env r.units
    results <- forM us $ \u -> do
        res <- liftIO (act u)
        case res of
            Left e -> liftIO (env.logLine (stepLabel <> ": " <> e)) >> pure Nothing
            Right a -> pure (Just (u, a))
    let done = [x | Just x <- results]
    liftIO (mergeUnitStats r.out (T.unpack statsFile) [toStat u a | (u, a) <- done])
    pure done
  where
    stepLabel = kindName r.step

locationsStep :: Env -> StepRequest -> Step Text
locationsStep env r = do
    started <- liftIO getCurrentTime
    done <- perUnit env r "address_stats.json" (locationStats r.out) $ \u s ->
        (u.registryId.text, object ["locations" .= s.locations, "median_spacing_m" .= s.medianSpacing, "isolated" .= s.isolated])
    recordRows env started "locations" "nar" "derived" [OutputRow{unit = u, kind = "address_locations", path = unitFile r u "address_location_stats.csv", items = s.locations} | (u, s) <- done]
    pure ("locations: " <> tshow (length done) <> " units, " <> tshow (sum [s.locations | (_, s) <- done]) <> " locations")

matchStep :: Env -> StepRequest -> Step Text
matchStep env r = do
    let cfg = MatchConfig{outDir = r.out, maxDistance = fromMaybe 30 r.maxDistanceM}
    started <- liftIO getCurrentTime
    done <- perUnit env r "match_stats.json" (matchUnit cfg) $ \u s ->
        ( u.registryId.text
        , object
            [ "addresses" .= s.addresses
            , "inside" .= s.inside
            , "near" .= s.near
            , "unmatched" .= s.unmatched
            , "no_coords" .= s.noCoords
            , "buildings_matched" .= s.buildingsMatched
            , "footprints" .= s.footprints
            , "footprint_source" .= s.footprintSource
            ]
        )
    recordRows env started "match" "nar" "derived" [OutputRow{unit = u, kind = "matched_addresses", path = unitFile r u "matched_addresses.csv", items = s.inside + s.near} | (u, s) <- done]
    forM_ done $ \(u, s) -> liftIO (env.logLine ("match " <> u.registryId.text <> " " <> u.name <> ": " <> tshow s.inside <> " inside, " <> tshow s.near <> " near, " <> tshow s.unmatched <> " unmatched of " <> tshow s.addresses <> " (" <> s.footprintSource <> ")"))
    pure ("match: " <> tshow (length done) <> " units, " <> tshow (sum [s.inside + s.near | (_, s) <- done]) <> " of " <> tshow (sum [s.addresses | (_, s) <- done]) <> " addresses matched")

lidarBlocksStep :: Env -> StepRequest -> Step Text
lidarBlocksStep env r = do
    us <- loadUnits env r.units
    let tracking = r.out </> "lidar_blocks.csv"
    existing <- withExceptT ("lidar-blocks: " <>) . ExceptT $ readBlocks tracking
    final <-
        foldM
            ( \bs u -> do
                pts <- liftIO (unitLatLon r.out u)
                case pts of
                    Left e -> liftIO (env.logLine ("lidar-blocks: " <> e)) >> pure bs
                    Right ps -> do
                        let plan = generateBlocks u.registryId.text 1000 18 2 bs ps
                        liftIO (env.logLine ("lidar-blocks " <> u.registryId.text <> " " <> u.name <> ": " <> tshow plan.uncoveredBefore <> " uncovered, " <> tshow (length plan.newBlocks) <> " new blocks"))
                        pure (bs <> plan.newBlocks)
            )
            existing
            us
    liftIO (createDirectoryIfMissing True r.out >> writeBlocks tracking final)
    started <- liftIO getCurrentTime
    done <- perUnit env r "lidar_block_stats.json" (matchBlocks r.out final) $ \u (n, c) ->
        (u.registryId.text, object ["locations" .= n, "covered" .= c])
    recordRows env started "lidar-blocks" "nar" "derived" [OutputRow{unit = u, kind = "lidar_block_coverage", path = unitFile r u "address_lidar_blocks.csv", items = c} | (u, (_, c)) <- done]
    pure ("lidar-blocks: " <> tshow (length final - length existing) <> " new blocks (" <> tshow (length final) <> " in " <> T.pack tracking <> "), " <> tshow (sum [c | (_, (_, c)) <- done]) <> " of " <> tshow (sum [n | (_, (n, _)) <- done]) <> " locations covered")

energuideStep :: Env -> StepRequest -> Step Text
energuideStep env r = do
    us <- loadUnits env r.units
    http <- liftIO (newHttp env.cacheDir)
    files <- forM energuideFiles $ \(y, p) -> (,) y <$> localOrDownload env http (r.out </> "raw" </> ("energuide_" <> show y <> ".csv")) (energuideResourceUrl p)
    results <- withExceptT ("energuide: " <>) . ExceptT $ runGather env.logLine r.out (fromMaybe 2500 r.minAudits) files us
    liftIO $
        mergeUnitStats
            r.out
            "energuide_stats.json"
            [ ( u.registryId.text
              , object
                    [ "audits" .= s.auditsGathered
                    , "unit_fsas" .= s.unitFsaCount
                    , "selected_fsas" .= s.selectedFsas
                    , "by_level" .= Map.mapKeys tshow s.byLevel
                    , "by_eval_type" .= s.byEvalType
                    ]
              )
            | (u, s) <- results
            ]
    finished <- liftIO getCurrentTime
    recordRows env finished "energuide" "energuide" "open-data" [OutputRow{unit = u, kind = "training_audits", path = unitFile r u "training_audits_fsa.csv", items = s.auditsGathered} | (u, s) <- results]
    forM_ results $ \(u, s) -> liftIO (env.logLine ("energuide " <> u.registryId.text <> " " <> u.name <> ": " <> tshow s.auditsGathered <> " audits from " <> tshow s.selectedFsas <> " FSAs (" <> tshow s.unitFsaCount <> " own)"))
    pure ("energuide: " <> tshow (length results) <> " units, " <> tshow (sum [s.auditsGathered | (_, s) <- results]) <> " audits gathered")

-- | Phase 7 Audit_GatherMatch: address-level audits matched to NAR addresses.
auditMatchStep :: Env -> StepRequest -> Step Text
auditMatchStep env r = do
    us <- loadUnits env r.units
    files <- case r.extracts of
        Just fs -> pure fs
        Nothing -> do
            let d = r.out </> "private" </> "energuide_extract"
            found <- liftIO (try (listDirectory d))
            case found of
                Left (e :: IOException) -> throwE ("audit-match: no --extract given and " <> T.pack d <> " unreadable: " <> tshow e)
                Right names -> pure [d </> n | n <- L.sort names, takeExtension n == ".csv"]
    results <- withExceptT ("audit-match: " <>) . ExceptT $ matchAudits r.out files us
    liftIO $
        mergeUnitStats
            r.out
            "audit_match_stats.json"
            [ (u.registryId.text, object ["audits" .= s.auditsInUnit, "by_level" .= s.byLevel, "matched_locations" .= s.matchedLocations])
            | (u, s) <- results
            ]
    finished <- liftIO getCurrentTime
    recordRows env finished "audit-match" "energuide" "held-extract" [OutputRow{unit = u, kind = "matched_audits", path = unitFile r u "audits_matched.csv", items = s.matchedLocations} | (u, s) <- results]
    forM_ results $ \(u, s) -> liftIO (env.logLine ("audit-match " <> u.registryId.text <> " " <> u.name <> ": " <> tshow s.auditsInUnit <> " audits, " <> tshow s.matchedLocations <> " locations matched"))
    pure ("audit-match: " <> tshow (length files) <> " extract files, " <> tshow (sum [s.auditsInUnit | (_, s) <- results]) <> " audits in " <> tshow (length results) <> " units, " <> tshow (sum [s.matchedLocations | (_, s) <- results]) <> " locations matched")

{- | Every data step for the selected units, in process order. NAR must succeed
(everything else reads its output); any later step that fails is logged and
the pipeline continues. Microsoft footprints run only for units where ODB found
no buildings.
-}
pipelineStep :: Env -> StepRequest -> Step Text
pipelineStep env r = do
    nar <- ExceptT (runStep env r{step = StepNar})
    results <- forM [StepLocations, StepOdb, StepFootprints, StepMatch, StepLidarBlocks, StepLidar, StepEnerguide] $ \k -> do
        req <-
            if k /= StepFootprints
                then pure (Just r{step = k})
                else do
                    -- Fallback only where ODB came up empty.
                    odbCounts <- liftIO (readCounts (r.out </> "odb_stats.json"))
                    us <- loadUnits env r.units
                    let need = [u.registryId.text | u <- us, Map.findWithDefault 0 u.registryId.text odbCounts == 0]
                    pure (if null need then Nothing else Just r{step = k, units = Just need})
        case req of
            Nothing -> pure (kindName k <> ": not needed")
            Just q -> do
                liftIO (env.logLine ("pipeline: " <> kindName k))
                res <- liftIO (runStep env q)
                pure (either (\e -> kindName k <> " FAILED: " <> e) id res)
    manifest <- liftIO (runStep env r{step = StepManifest, units = Nothing})
    pure (T.intercalate "; " ([nar] <> results <> [either ("manifest FAILED: " <>) id manifest]))

-- | Unit counts from a stats file whose values are numbers (odb_stats.json).
readCounts :: FilePath -> IO (Map.Map Text Int)
readCounts p = do
    exists <- doesFileExist p
    if not exists
        then pure Map.empty
        else do
            raw <- BS.readFile p
            pure $ case eitherDecodeStrict' raw of
                Right (Object o) -> Map.fromList [(Key.toText k, n) | (k, Number v) <- KM.toList o, Just n <- [toBoundedInteger v]]
                _ -> Map.empty

unitFile :: StepRequest -> Unit -> FilePath -> Text
unitFile r u f = T.pack (r.out </> "units" </> unitDirName u </> f)

recordRows :: Env -> UTCTime -> Text -> Text -> Text -> [OutputRow] -> Step ()
recordRows env started cmd src rel rows = case env.pool of
    Nothing -> pure ()
    Just p -> do
        finished <- liftIO getCurrentTime
        rec <- liftIO (runDb p (recordOutputs started finished cmd src rel rows))
        either (throwE . missingUnits) (const (pure ())) rec

{- | A file already at the local path (as the prototype leaves it) wins; otherwise
download through the cache and link it there.
-}
localOrDownload :: Env -> Http -> FilePath -> Text -> Step FilePath
localOrDownload env http local url = do
    have <- liftIO (doesFileExist local)
    size <- liftIO (if have then getFileSize local else pure 0)
    if size > 0
        then liftIO (env.logLine ("using " <> T.pack local)) >> pure local
        else do
            liftIO (env.logLine ("downloading " <> url))
            f <- withExceptT (("download: " <>) . T.pack . show) . ExceptT $ download http url
            liftIO $ do
                createDirectoryIfMissing True (takeDirectory local)
                exists <- doesPathExist local
                when exists (removeFile local)
                target <- makeAbsolute f.path
                createFileLink target local
            pure local

tshow :: (Show a) => a -> Text
tshow = T.pack . show
