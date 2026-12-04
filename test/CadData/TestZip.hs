-- | Writes small ZIP archives for tests, with real CRC-32s (GDAL's /vsizip/ checks them).
module CadData.TestZip
    ( TestEntry (..)
    , writeTestZip
    ) where

import Codec.Compression.Zlib.Raw qualified as Raw
import Data.Binary.Put (Put, putByteString, putLazyByteString, putWord16le, putWord32le, runPut)
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BLC
import Data.Digest.CRC32 (crc32)
import Data.Int (Int64)

data TestEntry = TestEntry
    { name :: String
    , body :: BL.ByteString
    , deflate :: Bool
    }

writeTestZip :: FilePath -> [TestEntry] -> IO ()
writeTestZip path entries = BL.writeFile path (runPut archive)
  where
    packed = [(e, if e.deflate then Raw.compress e.body else e.body) | e <- entries]
    sizes = [30 + nameLen e + BL.length p | (e, p) <- packed]
    offsets = scanl (+) 0 sizes
    cdStart = sum sizes
    central = runPut (mapM_ centralRecord (zip packed offsets))
    archive = do
        mapM_ localRecord packed
        putLazyByteString central
        putWord32le 0x06054b50
        putWord16le 0 >> putWord16le 0
        putWord16le (fromIntegral (length entries)) >> putWord16le (fromIntegral (length entries))
        putWord32le (fromIntegral (BL.length central))
        putWord32le (fromIntegral cdStart)
        putWord16le 0

    localRecord :: (TestEntry, BL.ByteString) -> Put
    localRecord (e, p) = do
        putWord32le 0x04034b50
        putWord16le 20 >> putWord16le 0 >> putWord16le (method e)
        putWord16le 0 >> putWord16le 0 >> putWord32le (crc32 e.body)
        putWord32le (fromIntegral (BL.length p)) >> putWord32le (fromIntegral (BL.length e.body))
        putWord16le (fromIntegral (nameLen e)) >> putWord16le 0
        putByteString (BL.toStrict (BLC.pack e.name))
        putLazyByteString p

    centralRecord :: ((TestEntry, BL.ByteString), Int64) -> Put
    centralRecord ((e, p), off) = do
        putWord32le 0x02014b50
        putWord16le 20 >> putWord16le 20 >> putWord16le 0 >> putWord16le (method e)
        putWord16le 0 >> putWord16le 0 >> putWord32le (crc32 e.body)
        putWord32le (fromIntegral (BL.length p)) >> putWord32le (fromIntegral (BL.length e.body))
        putWord16le (fromIntegral (nameLen e)) >> putWord16le 0 >> putWord16le 0
        putWord16le 0 >> putWord16le 0 >> putWord32le 0
        putWord32le (fromIntegral off)
        putByteString (BL.toStrict (BLC.pack e.name))

    method e = if e.deflate then 8 else 0
    nameLen e = fromIntegral (length e.name) :: Int64
