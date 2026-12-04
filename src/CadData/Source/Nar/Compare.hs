{- | Exit test for the NAR loader: compare two output folders (this loader's and
the Python prototype's), unit by unit.

Checks, per the implementation plan:

1. @addresses@, @residential@, @locations@, @residential_locations@ and
   @no_coords@ in @nar_stats.json@ are equal (a missing @no_coords@ counts as 0).
2. The sets of @ADDR_GUID@ in each unit's @addresses_nar.csv@ are identical.
3. For every @ADDR_GUID@, latitude and longitude agree within the tolerance.
-}
module CadData.Source.Nar.Compare
    ( CompareReport (..)
    , UnitCompare (..)
    , compareOutputs
    , renderReport
    ) where

import CadData.Registry.Parse (unitDirName)
import CadData.Registry.Types (RegistryId (..), Unit (..))
import CadData.Source.Nar.Row (csvRecords, field, headerIndex, parseDouble)
import Control.Exception (IOException, evaluate, try)
import Control.Monad (foldM, forM)
import Data.Aeson (Value (..), eitherDecodeStrict')
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Short (ShortByteString)
import Data.ByteString.Short qualified as SBS
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)
import System.FilePath ((</>))

data UnitCompare = UnitCompare
    { unitId :: !Text
    , statsOurs :: !(Map Text Int)
    , statsTheirs :: !(Map Text Int)
    , onlyOurs :: !Int
    , onlyTheirs :: !Int
    , coordMismatches :: !Int
    , maxCoordDiff :: !Double
    , examples :: ![Text]
    -- ^ First few differences, for the report.
    }
    deriving stock (Eq, Show)

data CompareReport = CompareReport
    { units :: ![UnitCompare]
    , tolerance :: !Double
    , problems :: ![Text]
    -- ^ Missing files or unreadable stats.
    }
    deriving stock (Eq, Show)

statKeys :: [Text]
statKeys = ["addresses", "residential", "locations", "residential_locations", "no_coords"]

compareOutputs :: Double -> FilePath -> FilePath -> [Unit] -> IO CompareReport
compareOutputs tol ours theirs us = do
    (sOurs, pOurs) <- readStats (ours </> "nar_stats.json")
    (sTheirs, pTheirs) <- readStats (theirs </> "nar_stats.json")
    results <- forM us $ \u -> do
        let rel = "units" </> unitDirName u </> "addresses_nar.csv"
            uid = u.registryId.text
        theirRows <- readAddresses (theirs </> rel)
        ourRows <- readAddresses (ours </> rel)
        -- Force each unit's result before the next unit is read, so only one
        -- unit's addresses are in memory at a time.
        evaluate $ case (theirRows, ourRows) of
            (Left e, _) -> Left ("theirs " <> uid <> ": " <> e)
            (_, Left e) -> Left ("ours " <> uid <> ": " <> e)
            (Right t, Right o) -> let c = compareUnit tol uid (unitStats uid sOurs) (unitStats uid sTheirs) o t in forceExamples c `seq` Right c
    pure
        CompareReport
            { units = [r | Right r <- results]
            , tolerance = tol
            , problems = pOurs <> pTheirs <> [e | Left e <- results]
            }

type Coords = (ShortByteString, ShortByteString)

forceExamples :: UnitCompare -> ()
forceExamples c = foldr (\t acc -> T.length t `seq` acc) () c.examples

compareUnit :: Double -> Text -> Map Text Int -> Map Text Int -> Map ShortByteString Coords -> Map ShortByteString Coords -> UnitCompare
compareUnit tol uid sOurs sTheirs o t =
    UnitCompare
        { unitId = uid
        , statsOurs = sOurs
        , statsTheirs = sTheirs
        , onlyOurs = Map.size onlyO
        , onlyTheirs = Map.size onlyT
        , coordMismatches = length bad
        , maxCoordDiff = maximum (0 : [d | Just d <- diffs])
        , examples =
            take 5 (["only ours: " <> txt g | g <- Map.keys onlyO] <> ["only theirs: " <> txt g | g <- Map.keys onlyT])
                <> take 5 ["coords " <> txt g <> ": ours " <> pair a <> " theirs " <> pair b | (g, (a, b)) <- bad]
        }
  where
    onlyO = Map.difference o t
    onlyT = Map.difference t o
    both = Map.toList (Map.intersectionWith (,) o t)
    diffOf (a, b) = case (coords a, coords b) of
        (Nothing, Nothing) -> Just 0
        (Just (la1, lo1), Just (la2, lo2)) -> Just (max (abs (la1 - la2)) (abs (lo1 - lo2)))
        _ -> Nothing
    diffs = map (diffOf . snd) both
    bad = [(g, ab) | ((g, ab), d) <- zip both diffs, maybe True (> tol) d]
    coords (la, lo) = (,) <$> parseDouble (SBS.fromShort la) <*> parseDouble (SBS.fromShort lo)
    txt = decodeUtf8With lenientDecode . SBS.fromShort
    pair (la, lo) = txt la <> "," <> txt lo

-- | @ADDR_GUID -> (BG_LATITUDE, BG_LONGITUDE)@ for one unit's output file.
readAddresses :: FilePath -> IO (Either Text (Map ShortByteString Coords))
readAddresses path = do
    r <- try (BL.readFile path)
    case r of
        Left (e :: IOException) -> pure (Left (T.pack (show e)))
        Right body -> case csvRecords body of
            [] -> pure (Right Map.empty)
            hdr : rows -> do
                let h = headerIndex hdr
                    add m row =
                        let !la = SBS.toShort (field h "BG_LATITUDE" row)
                            !lo = SBS.toShort (field h "BG_LONGITUDE" row)
                         in pure $! Map.insert (SBS.toShort (field h "ADDR_GUID" row)) (la, lo) m
                Right <$> foldM add Map.empty rows

readStats :: FilePath -> IO (Map Text (Map Text Int), [Text])
readStats path = do
    r <- try (BS.readFile path)
    pure $ case r of
        Left (e :: IOException) -> (Map.empty, [T.pack (show e)])
        Right bs -> case eitherDecodeStrict' bs of
            Right (Object o)
                | Just (Object st) <- KM.lookup "stats" o ->
                    (Map.fromList [(Key.toText k, numbers v) | (k, v) <- KM.toList st], [])
            _ -> (Map.empty, [T.pack path <> ": no stats object"])
  where
    numbers v = case v of
        Object m -> Map.fromList [(Key.toText k, n) | (k, Number s) <- KM.toList m, Just n <- [toBoundedInteger s]]
        _ -> Map.empty

unitStats :: Text -> Map Text (Map Text Int) -> Map Text Int
unitStats uid m = Map.fromList [(k, Map.findWithDefault 0 k s) | k <- statKeys]
  where
    s = Map.findWithDefault Map.empty uid m

-- | Report text and whether every check passed.
renderReport :: CompareReport -> (Text, Bool)
renderReport rep = (T.unlines (header <> concatMap unitLines rep.units <> map ("PROBLEM " <>) rep.problems <> [verdict]), ok)
  where
    unitOk u = u.statsOurs == u.statsTheirs && u.onlyOurs == 0 && u.onlyTheirs == 0 && u.coordMismatches == 0
    ok = null rep.problems && not (null rep.units) && all unitOk rep.units
    header = ["NAR exit test, coordinate tolerance " <> tshow rep.tolerance <> " degrees", ""]
    unitLines u =
        [ (if unitOk u then "PASS " else "FAIL ") <> u.unitId
            <> "  addresses " <> stat u "addresses"
            <> "  ids only-ours/only-theirs " <> tshow u.onlyOurs <> "/" <> tshow u.onlyTheirs
            <> "  coord mismatches " <> tshow u.coordMismatches
            <> "  max diff " <> tshow u.maxCoordDiff
        ]
            <> ["     stat " <> k <> ": ours " <> tshow a <> " theirs " <> tshow b | (k, a) <- Map.toList u.statsOurs, let b = Map.findWithDefault 0 k u.statsTheirs, a /= b]
            <> map ("     " <>) u.examples
    stat u k = tshow (Map.findWithDefault 0 k u.statsOurs) <> "/" <> tshow (Map.findWithDefault 0 k u.statsTheirs)
    verdict = if ok then "RESULT: PASS (all units match)" else "RESULT: FAIL"

tshow :: (Show a) => a -> Text
tshow = T.pack . show
