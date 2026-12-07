{- | Phase 7 @Audit_GatherMatch@: match address-level EnerGuide audits (the
extract Lightspark holds; never committed, read from a runtime path) to the
unit's NAR addresses.

Each audit's @CLIENTADDR@ is parsed with 'parseFreeText'; each NAR address is
built from its structured fields with 'standardize'. Match levels, tried in
order:

* @postal@: full key equal and the same 6-character postal code;
* @fsa@: full key equal within the audit's FSA, one NAR location;
* @full@: full key equal anywhere in the unit, one NAR location;
* @loose@: civic and name equal within the FSA, one NAR location;
* @ambiguous@: a key matched several locations; @none@: nothing matched.

An audit belongs to the unit when its FSA is one of the unit's FSAs (from
@MAIL_POSTAL_CODE@). Output @audits_matched.csv@: the extract's columns plus
@ADDR_GUID@, @LOC_GUID@, @ADDRESS_KEY@, @MATCH_LEVEL@.
-}
module CadData.Phase.AuditMatch
    ( AuditMatchStats (..)
    , MatchLevel (..)
    , NarAddr (..)
    , NarIndex
    , buildIndex
    , levelName
    , lookupAudit
    , matchAudits
    ) where

import CadData.Address.Standardize (Address (..), fullKey, looseKey, parseFreeText, standardize)
import CadData.Phase.Audit (fsaOf)
import CadData.Registry.Parse (unitDirName)
import CadData.Registry.Types (RegistryId (..), Unit (..))
import CadData.Source.Nar.Row (Header, csvLine, csvRecords, field, headerIndex)
import Control.Exception (IOException, finally, try)
import Control.Monad (forM)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder (hPutBuilder)
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List qualified as L
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error qualified as TEE
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO (BufferMode (BlockBuffering), IOMode (WriteMode), hClose, hSetBinaryMode, hSetBuffering, openFile)

data MatchLevel = LevelPostal | LevelFsa | LevelFull | LevelLoose | LevelAmbiguous | LevelNone
    deriving stock (Eq, Ord, Show, Enum, Bounded)

levelName :: MatchLevel -> Text
levelName l = case l of
    LevelPostal -> "postal"
    LevelFsa -> "fsa"
    LevelFull -> "full"
    LevelLoose -> "loose"
    LevelAmbiguous -> "ambiguous"
    LevelNone -> "none"

-- | One NAR address as indexed.
data NarAddr = NarAddr
    { addrGuid :: !ByteString
    , locGuid :: !ByteString
    , postal :: !ByteString
    }
    deriving stock (Eq, Show)

data NarIndex = NarIndex
    { byFull :: !(Map Text [NarAddr])
    , byLoose :: !(Map Text [NarAddr])
    }

-- | Postal code without spaces, upper case.
cleanPostal :: ByteString -> ByteString
cleanPostal = BC.map up . BC.filter (/= ' ')
  where
    up c = if c >= 'a' && c <= 'z' then toEnum (fromEnum c - 32) else c

utf8 :: ByteString -> Text
utf8 = TE.decodeUtf8With TEE.lenientDecode

-- | Index NAR rows (header of @addresses_nar.csv@) by full and loose key.
buildIndex :: Header -> [[ByteString]] -> NarIndex
buildIndex h rows =
    NarIndex
        { byFull = Map.fromListWith (flip (<>)) [(fullKey a, [n]) | (a, n) <- entries]
        , byLoose = Map.fromListWith (flip (<>)) [(looseKey a, [n]) | (a, n) <- entries]
        }
  where
    entries =
        [ (a, NarAddr{addrGuid = f "ADDR_GUID" row, locGuid = f "LOC_GUID" row, postal = cleanPostal (f "MAIL_POSTAL_CODE" row)})
        | row <- rows
        , let a = standardize (t "APT_NO_LABEL" row) (t "CIVIC_NO" row <> t "CIVIC_NO_SUFFIX" row) (t "OFFICIAL_STREET_NAME" row) (t "OFFICIAL_STREET_TYPE" row) (t "OFFICIAL_STREET_DIR" row)
        , not (T.null a.civic)
        ]
    f = field h
    t k row = utf8 (f k row)

-- | Distinct locations among candidates (several addresses can share one LOC_GUID).
locations :: [NarAddr] -> [NarAddr]
locations = L.nubBy (\a b -> a.locGuid == b.locGuid)

{- | Match one audit address and postal code. Returns the level and, when
matched, the chosen NAR address (the unit-less one when several units share a
location).
-}
lookupAudit :: NarIndex -> Text -> ByteString -> (MatchLevel, Maybe NarAddr, Text)
lookupAudit ix rawAddr rawPostal
    | T.null a.civic = (LevelNone, Nothing, key)
    | otherwise = case firstHit of
        Just (l, n) -> (l, Just n, key)
        Nothing
            | any ((> 1) . length . locations) [full, inFsa full, inFsa loose] -> (LevelAmbiguous, Nothing, key)
            | otherwise -> (LevelNone, Nothing, key)
  where
    a = parseFreeText rawAddr
    key = fullKey a
    pc = cleanPostal rawPostal
    fsa = fsaOf pc
    full = Map.findWithDefault [] key ix.byFull
    loose = Map.findWithDefault [] (looseKey a) ix.byLoose
    inFsa = filter (\n -> fsa /= Nothing && fsaOf n.postal == fsa)
    samePostal = filter (\n -> BS.length pc == 6 && n.postal == pc)
    one l cands = case locations cands of
        [n] -> Just (l, pickAddr n.locGuid cands)
        _ -> Nothing
    -- Prefer the record with the audit's unit, else the first.
    pickAddr lg cands = case filter (\n -> n.locGuid == lg) cands of
        n : _ -> n
        [] -> NarAddr{addrGuid = "", locGuid = lg, postal = ""}
    firstHit = case one LevelPostal (samePostal full) of
        Just r -> Just r
        Nothing -> case one LevelFsa (inFsa full) of
            Just r -> Just r
            Nothing -> case one LevelFull full of
                Just r -> Just r
                Nothing -> one LevelLoose (inFsa loose)

data AuditMatchStats = AuditMatchStats
    { auditsInUnit :: !Int
    , byLevel :: !(Map Text Int)
    , matchedLocations :: !Int
    }
    deriving stock (Eq, Show)

-- | Upper-cased header, so @ClientAddr@ and @CLIENTADDR@ both work.
upperHeader :: [ByteString] -> Header
upperHeader = headerIndex . map (BC.map up)
  where
    up c = if c >= 'a' && c <= 'z' then toEnum (fromEnum c - 32) else c

{- | Match the extract (one or more CSV files) against each unit's
@addresses_nar.csv@ and write @audits_matched.csv@ per unit.
-}
matchAudits :: FilePath -> [FilePath] -> [Unit] -> IO (Either Text [(Unit, AuditMatchStats)])
matchAudits out extracts units = do
    loaded <- forM extracts $ \p -> do
        r <- try (BL.readFile p)
        pure $ case r of
            Left (e :: IOException) -> Left (T.pack p <> ": " <> T.pack (show e))
            Right body -> case csvRecords body of
                hdr : rows -> Right (hdr, upperHeader hdr, rows)
                [] -> Left (T.pack p <> ": empty file")
    case sequence loaded of
        Left e -> pure (Left e)
        Right [] -> pure (Left "no extract files given")
        Right files@((hdr0, _, _) : _) -> do
            results <- forM units $ \u -> do
                let dir = out </> "units" </> unitDirName u
                r <- try (BL.readFile (dir </> "addresses_nar.csv"))
                case r of
                    Left (e :: IOException) -> pure (Left (u.registryId.text <> ": " <> T.pack (show e)))
                    Right body -> case csvRecords body of
                        [] -> pure (Left (u.registryId.text <> ": empty addresses_nar.csv"))
                        nh : nrows -> do
                            let h = headerIndex nh
                                ix = buildIndex h nrows
                                fsas = Set.fromList [f | row <- nrows, Just f <- [fsaOf (field h "MAIL_POSTAL_CODE" row)]]
                            createDirectoryIfMissing True dir
                            hOut <- openFile (dir </> "audits_matched.csv") WriteMode
                            hSetBinaryMode hOut True
                            hSetBuffering hOut (BlockBuffering (Just 65536))
                            counts <- newIORef (Map.empty :: Map Text Int)
                            locs <- newIORef Set.empty
                            n <- newIORef (0 :: Int)
                            ( do
                                    hPutBuilder hOut (csvLine (hdr0 <> ["ADDR_GUID", "LOC_GUID", "ADDRESS_KEY", "MATCH_LEVEL"]))
                                    sequence_
                                        [ do
                                            let pc = field fh "CLIENTPCODE" row
                                                (lvl, hit, key) = lookupAudit ix (utf8 (field fh "CLIENTADDR" row)) pc
                                                -- Align to the first file's columns when files differ.
                                                aligned = if fhdr == hdr0 then row else [field fh (BC.map upC c) row | c <- hdr0]
                                            modifyIORef' n (+ 1)
                                            modifyIORef' counts (Map.insertWith (+) (levelName lvl) 1)
                                            mapM_ (\x -> modifyIORef' locs (Set.insert x.locGuid)) hit
                                            hPutBuilder hOut (csvLine (aligned <> [maybe "" (.addrGuid) hit, maybe "" (.locGuid) hit, TE.encodeUtf8 key, TE.encodeUtf8 (levelName lvl)]))
                                        | (fhdr, fh, rows) <- files
                                        , row <- rows
                                        , Just f <- [fsaOf (field fh "CLIENTPCODE" row)]
                                        , Set.member f fsas
                                        ]
                                )
                                `finally` hClose hOut
                            total <- readIORef n
                            c <- readIORef counts
                            l <- readIORef locs
                            pure (Right (u, AuditMatchStats{auditsInUnit = total, byLevel = c, matchedLocations = Set.size l}))
            pure (sequence results)
  where
    upC c = if c >= 'a' && c <= 'z' then toEnum (fromEnum c - 32) else c
