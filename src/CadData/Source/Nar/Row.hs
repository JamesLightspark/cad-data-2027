{- | Row-level helpers for NAR CSV files: splitting records, header lookups,
keys, coordinates and output encoding.

Observed June 2026 layout (see the ledger): @Locations/Location_<prov>*.csv@
carry @LOC_GUID, CSD_CODE, BG_LATITUDE, BG_LONGITUDE@; @Addresses/Address_<prov>*.csv@
carry the civic address, @BG_X/BG_Y@ (EPSG:3347) and @BU_USE@ but no @CSD_CODE@.
Columns are always found by header name.
-}
module CadData.Source.Nar.Row
    ( Header
    , cleanUtf8
    , csvLine
    , csvRecords
    , entryProvince
    , fallbackCoords
    , field
    , formatCoord
    , headerIndex
    , isResidential
    , locKey
    , outputColumns
    , parseDouble
    , provinceCode
    , splitRecord
    ) where

import CadData.Geo.Lambert (GeoPoint (..), LambertPoint (..), fromStatCanLambert)
import CadData.Source.Nar.Types (LocKey (..))
import Data.Bits (shiftL, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder (Builder)
import Data.ByteString.Builder qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BLC
import Data.ByteString.Short qualified as SBS
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8With, decodeUtf8', encodeUtf8)
import Data.Text.Encoding.Error (lenientDecode)
import Data.Text.Read qualified as TR
import Data.Word (Word64, Word8)
import Text.Printf (printf)

-- | Column name to position.
type Header = Map ByteString Int

headerIndex :: [ByteString] -> Header
headerIndex cols = Map.fromListWith (\_new old -> old) (zip cols [0 ..])

-- | Value of a named column; missing columns and short rows read as empty.
field :: Header -> ByteString -> [ByteString] -> ByteString
field h name row = case Map.lookup name h of
    Nothing -> BS.empty
    Just i -> case drop i row of
        v : _ -> v
        [] -> BS.empty

-- | StatCan province codes used in NAR file names.
provinceCode :: Text -> Maybe Text
provinceCode p = lookup (T.toUpper p) table
  where
    table =
        [ ("NL", "10"), ("PE", "11"), ("NS", "12"), ("NB", "13"), ("QC", "24"), ("ON", "35"), ("MB", "46")
        , ("SK", "47"), ("AB", "48"), ("BC", "59"), ("YT", "60"), ("NT", "61"), ("NU", "62")
        ]

-- | Province code in an entry name: @Addresses/Address_35_part_1.csv@ gives @35@.
entryProvince :: Text -> Maybe Text
entryProvince n = case T.splitOn "_" n of
    _ : p : _ -> Just (T.takeWhile (/= '.') p)
    _ -> Nothing

isResidential :: ByteString -> Bool
isResidential u = u == "1" || u == "2"

{- | Records of a CSV entry, read lazily. A leading UTF-8 byte-order mark is dropped,
bytes that are not valid UTF-8 become U+FFFD, and quoted fields may span lines.
-}
csvRecords :: BL.ByteString -> [[ByteString]]
csvRecords body = go (map strictLine (BLC.lines (dropBom body)))
  where
    dropBom b = if BL.take 3 b == "\xEF\xBB\xBF" then BL.drop 3 b else b
    strictLine l = let s = BL.toStrict l in if not (BS.null s) && BC.last s == '\r' then BS.init s else s
    go [] = []
    go (l : ls)
        | BS.null l = go ls
        | even (BC.count '"' l) = splitRecord (cleanUtf8 l) : go ls
        | otherwise = joinQuoted l ls
    -- An odd number of quotes means a quoted field continues on the next line.
    joinQuoted acc [] = [splitRecord (cleanUtf8 acc)]
    joinQuoted acc (l : ls)
        | even (BC.count '"' acc') = splitRecord (cleanUtf8 acc') : go ls
        | otherwise = joinQuoted acc' ls
      where
        acc' = acc <> "\n" <> l

{- | Split one record the way Python's @csv@ module does by default: fields
separated by commas, double quotes around a field, @""@ for a literal quote,
and stray quotes inside an unquoted field kept as written.
-}
splitRecord :: ByteString -> [ByteString]
splitRecord l
    | BC.notElem '"' l = BC.split ',' l
    | otherwise = start [] (BC.unpack l)
  where
    start acc s = case s of
        '"' : rest -> quoted acc [] rest
        _ -> bare acc [] s
    bare acc cur s = case s of
        [] -> reverse (done cur : acc)
        ',' : rest -> start (done cur : acc) rest
        c : rest -> bare acc (c : cur) rest
    quoted acc cur s = case s of
        [] -> reverse (done cur : acc)
        '"' : '"' : rest -> quoted acc ('"' : cur) rest
        '"' : rest -> bare acc cur rest
        c : rest -> quoted acc (c : cur) rest
    done = BC.pack . reverse

-- | Replace invalid UTF-8 with U+FFFD; valid input is returned as is.
cleanUtf8 :: ByteString -> ByteString
cleanUtf8 b
    | BS.all (< 0x80) b = b
    | otherwise = case decodeUtf8' b of
        Right _ -> b
        Left _ -> encodeUtf8 (decodeUtf8With lenientDecode b)

-- | Compact key for a @LOC_GUID@ (see 'LocKey').
locKey :: ByteString -> LocKey
locKey g = case guidWords g of
    Just (hi, lo)
        | BS.all (\c -> c < 0x41 || c > 0x46) g -> LocGuidLower hi lo
        | BS.all (\c -> c < 0x61 || c > 0x66) g -> LocGuidUpper hi lo
    _ -> LocRaw (SBS.toShort g)

guidWords :: ByteString -> Maybe (Word64, Word64)
guidWords g
    | BS.length g /= 36 = Nothing
    | [8, 13, 18, 23] /= BS.elemIndices 0x2D g = Nothing
    | otherwise = do
        let hex = BS.filter (/= 0x2D) g
        hi <- hexWord (BS.take 16 hex)
        lo <- hexWord (BS.drop 16 hex)
        pure (hi, lo)
  where
    hexWord = BS.foldl' step (Just 0)
    step acc c = do
        v <- acc
        d <- hexDigit c
        pure (v `shiftL` 4 .|. fromIntegral d)

hexDigit :: Word8 -> Maybe Word8
hexDigit c
    | c >= 0x30 && c <= 0x39 = Just (c - 0x30)
    | c >= 0x61 && c <= 0x66 = Just (c - 0x57)
    | c >= 0x41 && c <= 0x46 = Just (c - 0x37)
    | otherwise = Nothing

{- | A decimal number as Python's @float()@ reads it (surrounding spaces, a leading
or trailing point and exponents allowed). @nan@ and @inf@ are rejected.
-}
parseDouble :: ByteString -> Maybe Double
parseDouble raw = case TR.signed TR.double (normalise t) of
    Right (v, rest) | T.null rest -> Just v
    _ -> Nothing
  where
    t = T.strip (decodeUtf8With lenientDecode raw)
    normalise s =
        let (sign, body) = case T.uncons s of
                Just (c, r) | c == '-' || c == '+' -> (T.singleton c, r)
                _ -> ("", s)
            body' = if "." `T.isPrefixOf` body then "0" <> body else body
            (mant, ex) = T.break (`elem` ['e', 'E']) body'
            mant' = if "." `T.isSuffixOf` mant then mant <> "0" else mant
         in sign <> mant' <> ex

-- | Seven decimals, like the prototype's @f"{v:.7f}"@.
formatCoord :: Double -> ByteString
formatCoord v = BC.pack (printf "%.7f" v)

{- | Coordinates for an address whose location has none: the address row's own
@BG_LATITUDE@/@BG_LONGITUDE@ if present, else @BG_X@/@BG_Y@ (EPSG:3347) converted.
Empty strings when neither is usable.
-}
fallbackCoords :: Header -> [ByteString] -> (ByteString, ByteString)
fallbackCoords h row
    | not (BS.null la) && not (BS.null lo) = (la, lo)
    | BS.null x || BS.null y = ("", "")
    | otherwise = case (parseDouble x, parseDouble y) of
        (Just px, Just py) -> case fromStatCanLambert LambertPoint{x = px, y = py} of
            Right g -> (formatCoord g.lat, formatCoord g.lon)
            Left _ -> ("", "")
        _ -> ("", "")
  where
    la = field h "BG_LATITUDE" row
    lo = field h "BG_LONGITUDE" row
    x = field h "BG_X" row
    y = field h "BG_Y" row

-- | Columns of @addresses_nar.csv@, identical to the prototype's output.
outputColumns :: [ByteString]
outputColumns =
    [ "ADDR_GUID", "LOC_GUID", "APT_NO_LABEL", "CIVIC_NO", "CIVIC_NO_SUFFIX"
    , "OFFICIAL_STREET_NAME", "OFFICIAL_STREET_TYPE", "OFFICIAL_STREET_DIR"
    , "CSD_CODE", "CSD_ENG_NAME", "MAIL_MUN_NAME", "MAIL_POSTAL_CODE"
    , "BG_LATITUDE", "BG_LONGITUDE", "BG_X", "BG_Y", "BU_USE", "BU_N_CIVIC_ADD", "PROV_CODE"
    ]

-- | One CSV line with Python's minimal quoting and @\\r\\n@ line ending.
csvLine :: [ByteString] -> Builder
csvLine fs = go fs <> B.string7 "\r\n"
  where
    go [] = mempty
    go [v] = esc v
    go (v : vs) = esc v <> B.char7 ',' <> go vs
    esc v
        | BS.any special v = B.char7 '"' <> B.byteString (BC.intercalate "\"\"" (BC.split '"' v)) <> B.char7 '"'
        | otherwise = B.byteString v
    special c = c == 0x2C || c == 0x22 || c == 0x0D || c == 0x0A
