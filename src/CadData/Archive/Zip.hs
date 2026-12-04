{- | Minimal streaming ZIP reader: list entries from the central directory, then
stream one entry at a time (stored or deflated), including ZIP64 archives.

NAR releases are a single 1.7 GB zip of per-province CSV files. Reading the
central directory and inflating one entry lazily keeps memory flat whatever
the archive size. Only @zlib@ and @binary@ are needed, so there is no bzip2
or zstd C dependency (NAR uses deflate). Encrypted entries are rejected.
-}
module CadData.Archive.Zip
    ( ZipEntry (..)
    , ZipError (..)
    , readCentralDirectory
    , withEntryContents
    ) where

import Codec.Compression.Zlib.Internal (DecompressError)
import Codec.Compression.Zlib.Raw qualified as Raw
import Control.Exception (IOException, evaluate, try)
import Control.Monad (replicateM, unless, when)
import Data.Binary.Get (Get, getByteString, getWord16le, getWord32le, getWord64le, runGetOrFail, skip)
import Data.Bits (testBit)
import Data.Maybe (fromMaybe)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)
import Data.Word (Word16, Word32, Word64)
import System.IO (Handle, IOMode (ReadMode), SeekMode (AbsoluteSeek), hFileSize, hSeek, withBinaryFile)

data ZipEntry = ZipEntry
    { path :: !Text
    -- ^ Name inside the archive, for example @Addresses/Address_35_part_1.csv@.
    , method :: !Word16
    -- ^ 0 stored, 8 deflate.
    , compressedSize :: !Word64
    , uncompressedSize :: !Word64
    , localHeaderOffset :: !Word64
    , encrypted :: !Bool
    }
    deriving stock (Eq, Show)

-- | Failures; entry-specific ones carry the entry path first.
data ZipError
    = ZipIo Text
    | ZipNoEndRecord
    | ZipMalformed Text
    | ZipUnsupportedMethod Text Word16
    | ZipEncrypted Text
    | ZipBadLocalHeader Text
    | ZipInflate Text Text
    deriving stock (Eq, Show)

sigEnd, sigEnd64, sigLocator64, sigCentral, sigLocal :: Word32
sigEnd = 0x06054b50
sigEnd64 = 0x06064b50
sigLocator64 = 0x07064b50
sigCentral = 0x02014b50
sigLocal = 0x04034b50

-- | Every entry in central-directory order.
readCentralDirectory :: FilePath -> IO (Either ZipError [ZipEntry])
readCentralDirectory file = ioGuard $ withBinaryFile file ReadMode $ \h -> do
    size <- hFileSize h
    let tailLen = min size (65535 + 22)
        tailStart = size - tailLen
    hSeek h AbsoluteSeek tailStart
    tailBytes <- BS.hGet h (fromIntegral tailLen)
    case findLast (le32 sigEnd) tailBytes of
        Nothing -> pure (Left ZipNoEndRecord)
        Just pos -> do
            let end = BS.drop pos tailBytes
            case runGet' getEnd end of
                Left e -> pure (Left e)
                Right (count16, cdSize32, cdOffset32)
                    | count16 /= 0xFFFF && cdSize32 /= 0xFFFFFFFF && cdOffset32 /= 0xFFFFFFFF ->
                        readEntries h (fromIntegral count16) (fromIntegral cdSize32) (fromIntegral cdOffset32)
                    | otherwise -> do
                        -- ZIP64: the locator sits 20 bytes before the end record.
                        let locatorAt = tailStart + fromIntegral pos - 20
                        if locatorAt < 0
                            then pure (Left (ZipMalformed "ZIP64 locator out of range"))
                            else do
                                hSeek h AbsoluteSeek locatorAt
                                loc <- BS.hGet h 20
                                case runGet' getLocator64 loc of
                                    Left e -> pure (Left e)
                                    Right end64At -> do
                                        hSeek h AbsoluteSeek (fromIntegral end64At)
                                        rec64 <- BS.hGet h 56
                                        case runGet' getEnd64 rec64 of
                                            Left e -> pure (Left e)
                                            Right (n, cdSize, cdOffset) -> readEntries h n cdSize cdOffset
  where
    readEntries :: Handle -> Int -> Word64 -> Word64 -> IO (Either ZipError [ZipEntry])
    readEntries h n cdSize cdOffset = do
        hSeek h AbsoluteSeek (fromIntegral cdOffset)
        cd <- BS.hGet h (fromIntegral cdSize)
        pure (runGet' (replicateM n getCentral) cd)

{- | Run the consumer on the entry's uncompressed bytes, read and inflated lazily.
The consumer must force everything it needs before returning: the file is closed afterwards.
-}
withEntryContents :: FilePath -> ZipEntry -> (BL.ByteString -> IO a) -> IO (Either ZipError a)
withEntryContents file e k
    | e.encrypted = pure (Left (ZipEncrypted e.path))
    | e.method /= 0 && e.method /= 8 = pure (Left (ZipUnsupportedMethod e.path e.method))
    | otherwise = ioGuard $ withBinaryFile file ReadMode $ \h -> do
        hSeek h AbsoluteSeek (fromIntegral e.localHeaderOffset)
        hdr <- BS.hGet h 30
        case runGet' getLocal hdr of
            Left _ -> pure (Left (ZipBadLocalHeader e.path))
            Right skipLen -> do
                hSeek h AbsoluteSeek (fromIntegral e.localHeaderOffset + 30 + fromIntegral skipLen)
                raw <- BL.hGetContents h
                let packed = BL.take (fromIntegral e.compressedSize) raw
                    body = if e.method == 8 then Raw.decompress packed else packed
                r <- try (k body >>= evaluate)
                pure $ case r of
                    Left (err :: DecompressError) -> Left (ZipInflate e.path (T.pack (show err)))
                    Right a -> Right a

-- Parsers -------------------------------------------------------------------

getEnd :: Get (Word16, Word32, Word32)
getEnd = do
    _sig <- getWord32le
    skip 6 -- disk numbers, entries on this disk
    total <- getWord16le
    cdSize <- getWord32le
    cdOffset <- getWord32le
    pure (total, cdSize, cdOffset)

getLocator64 :: Get Word64
getLocator64 = do
    sig <- getWord32le
    unless (sig == sigLocator64) (fail "no ZIP64 locator")
    skip 4
    getWord64le

getEnd64 :: Get (Int, Word64, Word64)
getEnd64 = do
    sig <- getWord32le
    unless (sig == sigEnd64) (fail "no ZIP64 end record")
    skip (8 + 2 + 2 + 4 + 4 + 8) -- size, versions, disks, entries on this disk
    total <- getWord64le
    cdSize <- getWord64le
    cdOffset <- getWord64le
    pure (fromIntegral total, cdSize, cdOffset)

getCentral :: Get ZipEntry
getCentral = do
    sig <- getWord32le
    unless (sig == sigCentral) (fail "bad central directory signature")
    skip 4 -- versions
    flags <- getWord16le
    method <- getWord16le
    skip 8 -- time, date, crc
    csize32 <- getWord32le
    usize32 <- getWord32le
    nameLen <- getWord16le
    extraLen <- getWord16le
    commentLen <- getWord16le
    skip 8 -- disk start, attributes
    offset32 <- getWord32le
    nameBytes <- getByteString (fromIntegral nameLen)
    extra <- getByteString (fromIntegral extraLen)
    skip (fromIntegral commentLen)
    let need32 v = v == 0xFFFFFFFF
    (usize, csize, offset) <- case zip64Fields extra of
        Nothing -> pure (fromIntegral usize32, fromIntegral csize32, fromIntegral offset32)
        Just body -> either fail pure $ case runGetOrFail (zip64 (need32 usize32) (need32 csize32) (need32 offset32)) (BL.fromStrict body) of
            Left (_, _, m) -> Left m
            Right (_, _, (u, c, o)) ->
                Right
                    ( fromMaybe (fromIntegral usize32) u
                    , fromMaybe (fromIntegral csize32) c
                    , fromMaybe (fromIntegral offset32) o
                    )
    pure
        ZipEntry
            { path = decodeUtf8With lenientDecode nameBytes
            , method
            , compressedSize = csize
            , uncompressedSize = usize
            , localHeaderOffset = offset
            , encrypted = testBit flags 0
            }
  where
    zip64 nu nc no = do
        u <- opt nu
        c <- opt nc
        o <- opt no
        pure (u, c, o)
    opt True = Just <$> getWord64le
    opt False = pure Nothing

-- | Body of the ZIP64 extended-information extra field (header id 1), if present.
zip64Fields :: BS.ByteString -> Maybe BS.ByteString
zip64Fields bs
    | BS.length bs < 4 = Nothing
    | otherwise =
        let hid = u16 (BS.take 2 bs)
            len = fromIntegral (u16 (BS.take 2 (BS.drop 2 bs)))
            body = BS.take len (BS.drop 4 bs)
         in if hid == 1 then Just body else zip64Fields (BS.drop (4 + len) bs)
  where
    u16 b = case BS.unpack b of
        [lo, hi] -> fromIntegral lo + 256 * fromIntegral hi :: Word16
        _ -> 0

-- | Bytes from the start of the local header to the start of the data: name plus extra field.
getLocal :: Get Int
getLocal = do
    sig <- getWord32le
    when (sig /= sigLocal) (fail "bad local header signature")
    skip 22
    nameLen <- getWord16le
    extraLen <- getWord16le
    pure (fromIntegral nameLen + fromIntegral extraLen)

runGet' :: Get a -> BS.ByteString -> Either ZipError a
runGet' g bs = case runGetOrFail g (BL.fromStrict bs) of
    Left (_, _, m) -> Left (ZipMalformed (T.pack m))
    Right (_, _, a) -> Right a

le32 :: Word32 -> BS.ByteString
le32 w = BS.pack [fromIntegral (w `div` (256 ^ i)) | i <- [0 .. 3 :: Int]]

-- | Offset of the last occurrence of the needle.
findLast :: BS.ByteString -> BS.ByteString -> Maybe Int
findLast needle hay = go (BS.length hay - BS.length needle)
  where
    go i
        | i < 0 = Nothing
        | BS.take (BS.length needle) (BS.drop i hay) == needle = Just i
        | otherwise = go (i - 1)

ioGuard :: IO (Either ZipError a) -> IO (Either ZipError a)
ioGuard act = do
    r <- try act
    pure $ case r of
        Left (err :: IOException) -> Left (ZipIo (T.pack (show err)))
        Right v -> v
