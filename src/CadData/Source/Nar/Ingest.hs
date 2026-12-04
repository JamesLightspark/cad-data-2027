{- | NAR addresses per registry unit, from a local release zip.

Two passes over the province files the selected units need:

1. @Locations/Location_<prov>*.csv@: keep @LOC_GUID -> (unit, CSD, lat, lon)@ for
   locations in a target CSD only, so memory is bounded by the target units.
2. @Addresses/Address_<prov>*.csv@: join each address to its location on
   @LOC_GUID@. Coordinates come from the location; if it has none, from the
   address row ('fallbackCoords').

Writes @<out>/units/<id>_<name>/addresses_nar.csv@ and merges per-unit stats and
bounding boxes into @<out>/nar_stats.json@, with the same columns and keys as
the Python prototype so the two outputs diff directly.
-}
module CadData.Source.Nar.Ingest
    ( NarConfig (..)
    , runNar
    ) where

import CadData.Archive.Zip (ZipEntry (..), readCentralDirectory, withEntryContents)
import CadData.Geo.BBox (BBox)
import CadData.Geo.BBox qualified as BBox
import CadData.Geo.Lambert (GeoPoint (..))
import CadData.Registry.Parse (csdToUnit, unitDirName)
import CadData.Registry.Types (CsdCode (..), RegistryId (..), Unit (..))
import CadData.Source.Nar.Row (Header, csvLine, csvRecords, entryProvince, fallbackCoords, field, headerIndex, isResidential, locKey, outputColumns, parseDouble, provinceCode)
import CadData.Source.Nar.Types (LocKey, LocationHit (..), NarError (..), NarSummary (..), UnitStats (..), emptyStats)
import Control.Exception (IOException, finally, try)
import Control.Monad (foldM, forM, unless)
import Data.Aeson (Value (..), eitherDecodeStrict', encode, toJSON)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder (hPutBuilder)
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Short qualified as SBS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath (takeBaseName, (</>))
import System.IO (BufferMode (BlockBuffering), Handle, IOMode (WriteMode), hClose, hSetBinaryMode, hSetBuffering, openFile)

data NarConfig = NarConfig
    { zipPath :: !FilePath
    , outDir :: !FilePath
    , units :: ![Unit]
    -- ^ Selected units, in registry order (first unit listing a CSD wins it).
    , provinces :: !(Maybe [Text])
    -- ^ Restrict to these provinces; default is every province of the selected units.
    , logLine :: !(Text -> IO ())
    }

-- | Pass 2 accumulator.
data Acc = Acc
    { stats :: !(IntMap UnitStats)
    , boxes :: !(IntMap BBox)
    , seenLoc :: !(Set LocKey)
    , seenResLoc :: !(Set LocKey)
    , rowsRead :: !Int
    }

runNar :: NarConfig -> IO (Either NarError NarSummary)
runNar cfg = do
    case provinceCodes cfg of
        Left err -> pure (Left err)
        Right codes -> do
            dirE <- readCentralDirectory cfg.zipPath
            case dirE of
                Left err -> pure (Left (NarZip err))
                Right entries -> do
                    let pick folder = [e | e <- entries, folder `T.isPrefixOf` e.path, ".csv" `T.isSuffixOf` e.path, maybe False (`elem` codes) (entryProvince e.path)]
                        locEntries = pick "Locations/Location_"
                        addrEntries = pick "Addresses/Address_"
                    if null locEntries
                        then pure (Left (NarNoEntries "Locations/Location_"))
                        else
                            if null addrEntries
                                then pure (Left (NarNoEntries "Addresses/Address_"))
                                else do
                                    locsE <- passLocations cfg locEntries
                                    case locsE of
                                        Left err -> pure (Left err)
                                        Right locs -> passAddresses cfg locs addrEntries

provinceCodes :: NarConfig -> Either NarError [Text]
provinceCodes cfg = forM provs $ \p -> maybe (Left (NarUnknownProvince p)) Right (provinceCode p)
  where
    provs = case cfg.provinces of
        Just ps -> ps
        Nothing -> Set.toList (Set.fromList [u.prov | u <- cfg.units])

-- Pass 1 ----------------------------------------------------------------------

passLocations :: NarConfig -> [ZipEntry] -> IO (Either NarError (Map LocKey LocationHit))
passLocations cfg entries = go Map.empty entries
  where
    csdIx :: Map ByteString Int
    csdIx =
        let ixOf = Map.fromList (zip [u.registryId | u <- cfg.units] [0 ..])
         in Map.fromList [(encodeUtf8 c.text, i) | (c, rid) <- Map.toList (csdToUnit cfg.units), Just i <- [Map.lookup rid ixOf]]
    go acc [] = pure (Right acc)
    go acc (e : es) = do
        r <- withEntryContents cfg.zipPath e $ \body -> case csvRecords body of
            [] -> pure (Right acc)
            hdr : rows -> do
                let h = headerIndex hdr
                if Map.notMember "LOC_GUID" h
                    then pure (Left (NarMissingColumn e.path "LOC_GUID"))
                    else do
                        acc' <- foldM (\m row -> pure $! addLocation h m row) acc rows
                        pure (Right acc')
        case r of
            Left zerr -> pure (Left (NarZip zerr))
            Right (Left err) -> pure (Left err)
            Right (Right acc') -> do
                cfg.logLine ("locations " <> e.path <> " " <> tshow (Map.size acc'))
                go acc' es
    addLocation :: Header -> Map LocKey LocationHit -> [ByteString] -> Map LocKey LocationHit
    addLocation h m row = case Map.lookup csdCode csdIx of
        Nothing -> m
        Just i ->
            Map.insert
                (locKey (field h "LOC_GUID" row))
                LocationHit
                    { unitIx = i
                    , csd = SBS.toShort csdCode
                    , hitLat = SBS.toShort (field h "BG_LATITUDE" row)
                    , hitLon = SBS.toShort (field h "BG_LONGITUDE" row)
                    }
                m
      where
        csdCode = field h "CSD_CODE" row

-- Pass 2 ----------------------------------------------------------------------

passAddresses :: NarConfig -> Map LocKey LocationHit -> [ZipEntry] -> IO (Either NarError NarSummary)
passAddresses cfg locs entries = do
    handles <- newIORef IntMap.empty
    result <- go handles acc0 entries `finally` (readIORef handles >>= mapM_ hClose)
    case result of
        Left err -> pure (Left err)
        Right acc -> do
            written <- try (writeStats cfg acc)
            pure $ case written of
                Left (ex :: IOException) -> Left (NarOutput (tshow ex))
                Right () ->
                    Right
                        NarSummary
                            { release = T.pack (takeBaseName cfg.zipPath)
                            , perUnit = Map.fromList [(unitAt i, s) | (i, s) <- IntMap.toList acc.stats]
                            , perUnitBox = Map.fromList [(unitAt i, b) | (i, b) <- IntMap.toList acc.boxes]
                            , locationsKept = Map.size locs
                            , addressRowsRead = acc.rowsRead
                            }
  where
    acc0 = Acc{stats = IntMap.empty, boxes = IntMap.empty, seenLoc = Set.empty, seenResLoc = Set.empty, rowsRead = 0}
    unitVec = IntMap.fromList (zip [0 ..] cfg.units)
    unitAt i = maybe (RegistryId{text = "?"}) (.registryId) (IntMap.lookup i unitVec)
    go _ acc [] = pure (Right acc)
    go handles acc (e : es) = do
        r <- withEntryContents cfg.zipPath e $ \body -> case csvRecords body of
            [] -> pure (Right acc)
            hdr : rows -> do
                let h = headerIndex hdr
                if Map.notMember "LOC_GUID" h
                    then pure (Left (NarMissingColumn e.path "LOC_GUID"))
                    else Right <$> foldM (addAddress handles h) acc rows
        case r of
            Left zerr -> pure (Left (NarZip zerr))
            Right (Left err) -> pure (Left err)
            Right (Right acc') -> do
                cfg.logLine ("addresses " <> e.path <> " " <> tshow (sum [s.addresses | s <- IntMap.elems acc'.stats]))
                go handles acc' es

    addAddress :: IORef (IntMap Handle) -> Header -> Acc -> [ByteString] -> IO Acc
    addAddress handles h acc row = do
        let lg = field h "LOC_GUID" row
            key = locKey lg
            acc1 = acc{rowsRead = acc.rowsRead + 1}
        case Map.lookup key locs of
            Nothing -> pure $! acc1
            Just hit -> do
                let locLat = SBS.fromShort hit.hitLat
                    locLon = SBS.fromShort hit.hitLon
                    (lat, lon)
                        | not (BS.null locLat) && not (BS.null locLon) = (locLat, locLon)
                        | otherwise = fallbackCoords h row
                    value col
                        | col == "CSD_CODE" = SBS.fromShort hit.csd
                        | col == "BG_LATITUDE" = lat
                        | col == "BG_LONGITUDE" = lon
                        | otherwise = field h col row
                hdl <- unitHandle handles hit.unitIx
                hPutBuilder hdl (csvLine (map value outputColumns))
                let res = isResidential (field h "BU_USE" row)
                    newLoc = Set.notMember key acc1.seenLoc
                    newResLoc = res && Set.notMember key acc1.seenResLoc
                    pt = GeoPoint <$> parseDouble lat <*> parseDouble lon
                    s0 = IntMap.findWithDefault emptyStats hit.unitIx acc1.stats
                    s1 =
                        s0
                            { addresses = s0.addresses + 1
                            , residential = s0.residential + fromEnum res
                            , noCoords = s0.noCoords + maybe 1 (const 0) pt
                            , locations = s0.locations + fromEnum newLoc
                            , residentialLocations = s0.residentialLocations + fromEnum newResLoc
                            }
                    boxes' = case pt of
                        Nothing -> acc1.boxes
                        Just p -> IntMap.alter (Just . maybe (BBox.point p) (BBox.extend p)) hit.unitIx acc1.boxes
                pure $!
                    acc1
                        { stats = IntMap.insert hit.unitIx s1 acc1.stats
                        , boxes = boxes'
                        , seenLoc = if newLoc then Set.insert key acc1.seenLoc else acc1.seenLoc
                        , seenResLoc = if newResLoc then Set.insert key acc1.seenResLoc else acc1.seenResLoc
                        }

    unitHandle :: IORef (IntMap Handle) -> Int -> IO Handle
    unitHandle handles i = do
        open <- readIORef handles
        case (IntMap.lookup i open, IntMap.lookup i unitVec) of
            (Just hdl, _) -> pure hdl
            (Nothing, Nothing) -> ioError (userError ("unit index out of range: " <> show i))
            (Nothing, Just u) -> do
                let dir = cfg.outDir </> "units" </> unitDirName u
                createDirectoryIfMissing True dir
                hdl <- openFile (dir </> "addresses_nar.csv") WriteMode
                hSetBinaryMode hdl True
                hSetBuffering hdl (BlockBuffering (Just (1024 * 1024)))
                hPutBuilder hdl (csvLine outputColumns)
                modifyIORef' handles (IntMap.insert i hdl)
                pure hdl

    -- Merge into nar_stats.json, keeping other units' entries from earlier runs.
    writeStats :: NarConfig -> Acc -> IO ()
    writeStats c acc = do
        let path = c.outDir </> "nar_stats.json"
        exists <- doesFileExist path
        prev <-
            if exists
                then either (const KM.empty) asObject . eitherDecodeStrict' <$> BS.readFile path
                else pure KM.empty
        let sub k = maybe KM.empty asObject (KM.lookup k prev)
            statsObj = foldr (\(i, s) m -> KM.insert (Key.fromText (unitAt i).text) (statsJson s) m) (sub "stats") (IntMap.toList acc.stats)
            bboxObj = foldr (\(i, b) m -> KM.insert (Key.fromText (unitAt i).text) (toJSON (BBox.toList b)) m) (sub "bbox") (IntMap.toList acc.boxes)
            out =
                KM.insert "release" (String (T.pack (takeBaseName c.zipPath)))
                    . KM.insert "stats" (Object statsObj)
                    . KM.insert "bbox" (Object bboxObj)
                    $ prev
        createDirectoryIfMissing True c.outDir
        BL.writeFile path (encode (Object out))
        unless (IntMap.null acc.stats) $
            c.logLine ("NAR done: " <> T.intercalate ", " [(unitAt i).text <> " " <> tshow s.addresses | (i, s) <- sortOn fst (IntMap.toList acc.stats)])

    asObject v = case v of
        Object o -> o
        _ -> KM.empty

    statsJson s =
        Object
            ( KM.fromList
                [ ("addresses", toJSON s.addresses)
                , ("residential", toJSON s.residential)
                , ("no_coords", toJSON s.noCoords)
                , ("locations", toJSON s.locations)
                , ("residential_locations", toJSON s.residentialLocations)
                ]
            )

tshow :: (Show a) => a -> Text
tshow = T.pack . show
