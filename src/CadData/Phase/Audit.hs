{- | Phase 7 of the modelling process: @Audit_GatherFSA@, from the EnerGuide
Rating System open data (ECCC/NRCan, Open Government Portal, one CSV per
year, 433 fields, FSA level; FSAs with fewer than 10 homes suppressed).

A unit's FSAs come from the postal codes of its NAR addresses. Its training
audits are every evaluation in those FSAs; if there are fewer than the minimum
(about 2,500 in the process document), the search widens to FSAs that share
the first two characters with the unit's FSAs (the same district), then the
first character (the same postal region). Each widening is recorded per row in
@GATHER_LEVEL@ (0, 1, 2).

Two passes over the yearly files: count evaluations per FSA, then write each
unit's rows to @training_audits_fsa.csv@ (all source columns, plus
@GATHER_LEVEL@ and @SOURCE_YEAR@).
-}
module CadData.Phase.Audit
    ( AuditStats (..)
    , GatherPlan (..)
    , energuideFiles
    , energuideResourceUrl
    , fsaOf
    , planGather
    , runGather
    , unitFsas
    ) where

import CadData.Registry.Parse (unitDirName)
import CadData.Registry.Types (RegistryId (..), Unit (..))
import CadData.Source.Nar.Row (csvLine, csvRecords, field, headerIndex)
import Control.Exception (IOException, finally, try)
import Control.Monad (foldM, forM, forM_)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder (hPutBuilder)
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.Char (isAsciiUpper, isDigit)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO (BufferMode (BlockBuffering), IOMode (WriteMode), hClose, hSetBinaryMode, hSetBuffering, openFile)

-- | Open Government Portal resource paths of the yearly CSVs (dataset 0a7619fd-2ffe-44b5-9027-3dfcec0866fd).
energuideFiles :: [(Int, Text)]
energuideFiles =
    [ (2026, "15b6e00f-862b-4bbf-9b28-04b81a4eb87f/download/2026.csv")
    , (2025, "7ba57b86-2c58-4437-a49e-5f6f4af17666/download/2025.csv")
    , (2024, "35aeeb59-b793-4396-8833-7d605823a82f/download/2024.csv")
    , (2023, "258b26d9-df6d-4a24-8327-f0356df68b96/download/2023.csv")
    , (2022, "e96132c5-173b-423b-8d25-22b533c1e50f/download/2022.csv")
    , (2021, "c6a393ae-8138-4334-8d04-a3cd75c88935/download/2021.csv")
    ]

energuideResourceUrl :: Text -> Text
energuideResourceUrl p = "https://open.canada.ca/data/dataset/0a7619fd-2ffe-44b5-9027-3dfcec0866fd/resource/" <> p

-- | Forward sortation area of a postal code ("T2P 1J9" -> "T2P"), if well formed.
fsaOf :: ByteString -> Maybe ByteString
fsaOf raw = case BC.unpack (BC.take 3 (BC.filter (/= ' ') (BC.map up raw))) of
    s@[a, b, c] | isAsciiUpper a && isDigit b && isAsciiUpper c -> Just (BC.pack s)
    _ -> Nothing
  where
    up ch = if ch >= 'a' && ch <= 'z' then toEnum (fromEnum ch - 32) else ch

-- | The unit's FSAs from its NAR addresses (MAIL_POSTAL_CODE), with address counts.
unitFsas :: FilePath -> Unit -> IO (Either Text (Map ByteString Int))
unitFsas out u = do
    r <- try (BL.readFile (out </> "units" </> unitDirName u </> "addresses_nar.csv"))
    pure $ case r of
        Left (e :: IOException) -> Left (u.registryId.text <> ": " <> T.pack (show e))
        Right body -> case csvRecords body of
            hdr : rows -> let h = headerIndex hdr in Right (Map.fromListWith (+) [(f, 1) | row <- rows, Just f <- [fsaOf (field h "MAIL_POSTAL_CODE" row)]])
            [] -> Right Map.empty

data GatherPlan = GatherPlan
    { levels :: !(Map ByteString Int)
    -- ^ Selected FSAs and the widening level that added them.
    , audits :: !Int
    }
    deriving stock (Eq, Show)

-- | Widen from the unit's FSAs until at least @minAudits@ evaluations (or nothing wider exists).
planGather :: Int -> Map ByteString Int -> Set ByteString -> GatherPlan
planGather minAudits counts own = go 0 (Map.fromList [(f, 0) | f <- Set.toList own])
  where
    total sel = sum [Map.findWithDefault 0 f counts | f <- Map.keys sel]
    go lvl sel
        | total sel >= minAudits || lvl >= 2 = GatherPlan{levels = sel, audits = total sel}
        | otherwise =
            let n = 2 - lvl -- prefix length for the next level: 2, then 1
                prefixes = Set.fromList [BS.take n f | f <- Set.toList own]
                wider = Map.fromList [(f, lvl + 1) | f <- Map.keys counts, Set.member (BS.take n f) prefixes, Map.notMember f sel]
             in go (lvl + 1) (Map.union sel wider)

data AuditStats = AuditStats
    { unitFsaCount :: !Int
    , selectedFsas :: !Int
    , auditsGathered :: !Int
    , byLevel :: !(Map Int Int)
    , byEvalType :: !(Map Text Int)
    }
    deriving stock (Eq, Show)

-- | Both passes for a set of units over local yearly CSV files (year, path).
runGather :: (Text -> IO ()) -> FilePath -> Int -> [(Int, FilePath)] -> [Unit] -> IO (Either Text [(Unit, AuditStats)])
runGather logLine out minAudits files units = do
    fsasE <- forM units $ \u -> fmap ((,) u) <$> unitFsas out u
    case sequence fsasE of
        Left e -> pure (Left e)
        Right unitF -> do
            countsE <- foldM (\acc (y, p) -> either (pure . Left) (\m -> countFile y p m) acc) (Right Map.empty) files
            case countsE of
                Left e -> pure (Left e)
                Right counts -> do
                    logLine ("energuide: " <> T.pack (show (sum (Map.elems counts))) <> " evaluations in " <> T.pack (show (Map.size counts)) <> " FSAs")
                    let plans = [(i, u, f, planGather minAudits counts (Map.keysSet f)) | (i, (u, f)) <- zip [0 :: Int ..] unitF]
                        route = Map.fromListWith (<>) [(fsa, [(i, lvl)]) | (i, _, _, pl) <- plans, (fsa, lvl) <- Map.toList pl.levels]
                    handles <- newIORef Map.empty
                    statsRef <- newIORef Map.empty
                    let openFor i u hdr = do
                            hs <- readIORef handles
                            case Map.lookup i hs of
                                Just h -> pure h
                                Nothing -> do
                                    let dir = out </> "units" </> unitDirName u
                                    createDirectoryIfMissing True dir
                                    h <- openFile (dir </> "training_audits_fsa.csv") WriteMode
                                    hSetBinaryMode h True
                                    hSetBuffering h (BlockBuffering (Just (1024 * 1024)))
                                    hPutBuilder h (csvLine (hdr <> ["GATHER_LEVEL", "SOURCE_YEAR"]))
                                    modifyIORef' handles (Map.insert i h)
                                    pure h
                        unitAt = Map.fromList [(i, u) | (i, u, _, _) <- plans]
                    -- Every unit gets a file, header from the first source file.
                    firstHdr <- headerOf (map snd files)
                    forM_ (Map.toList unitAt) $ \(i, u) -> openFor i u firstHdr
                    ( forM_ files $ \(y, p) -> do
                            body <- BL.readFile p
                            case csvRecords body of
                                [] -> pure ()
                                hdr : rows -> do
                                    let h = headerIndex hdr
                                    forM_ rows $ \row ->
                                        case fsaOf (field h "CLIENTPCODE" row) >>= (`Map.lookup` route) of
                                            Nothing -> pure ()
                                            Just targets -> forM_ targets $ \(i, lvl) -> case Map.lookup i unitAt of
                                                Nothing -> pure ()
                                                Just u -> do
                                                    hd <- openFor i u hdr
                                                    hPutBuilder hd (csvLine (row <> [BC.pack (show lvl), BC.pack (show y)]))
                                                    let et = T.pack (BC.unpack (field h "EVALTYPE" row))
                                                    modifyIORef' statsRef (Map.insertWith addStats i (oneStat lvl et))
                            logLine ("energuide " <> T.pack (show y) <> " written")
                        )
                        `finally` (readIORef handles >>= mapM_ hClose)
                    st <- readIORef statsRef
                    pure . Right $
                        [ ( u
                          , (Map.findWithDefault emptyStats i st)
                                { unitFsaCount = Map.size f
                                , selectedFsas = Map.size pl.levels
                                }
                          )
                        | (i, u, f, pl) <- plans
                        ]
  where
    countFile _ p m = do
        r <- try (BL.readFile p)
        case r of
            Left (e :: IOException) -> pure (Left (T.pack (p <> ": " <> show e)))
            Right body -> case csvRecords body of
                [] -> pure (Right m)
                hdr : rows -> do
                    let h = headerIndex hdr
                        m' = go m rows
                        go !acc [] = acc
                        go !acc (row : rest) = case fsaOf (field h "CLIENTPCODE" row) of
                            Just f -> go (Map.insertWith (+) f 1 acc) rest
                            Nothing -> go acc rest
                    pure (Right m')
    headerOf ps = case ps of
        [] -> pure []
        p : _ -> do
            body <- BL.readFile p
            pure $ case csvRecords body of
                hdr : _ -> hdr
                [] -> []
    emptyStats = AuditStats{unitFsaCount = 0, selectedFsas = 0, auditsGathered = 0, byLevel = Map.empty, byEvalType = Map.empty}
    oneStat lvl et = emptyStats{auditsGathered = 1, byLevel = Map.singleton lvl 1, byEvalType = Map.singleton et 1}
    addStats a b =
        a
            { auditsGathered = a.auditsGathered + b.auditsGathered
            , byLevel = Map.unionWith (+) a.byLevel b.byLevel
            , byEvalType = Map.unionWith (+) a.byEvalType b.byEvalType
            }
