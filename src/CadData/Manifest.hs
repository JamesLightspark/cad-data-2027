{- | @manifest.csv@: one row per registry unit with the counts from every step,
ready to paste into the HomeIQ City Registry sheet (same columns as the
prototype's @manifest@ step).
-}
module CadData.Manifest
    ( writeManifest
    ) where

import CadData.Registry.Types (RegistryId (..), Unit (..))
import CadData.Source.Nar.Row (csvLine)
import Data.Aeson (Value (..), eitherDecodeStrict')
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString qualified as BS
import Data.ByteString.Builder (toLazyByteString)
import Data.ByteString.Lazy qualified as BL
import Data.Scientific (toBoundedInteger)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import System.Directory (doesFileExist)
import System.FilePath ((</>))

-- | Write @<out>/manifest.csv@ for the given units (normally the whole registry).
writeManifest :: FilePath -> [Unit] -> IO FilePath
writeManifest out us = do
    nar <- readObject (out </> "nar_stats.json")
    fp <- readObject (out </> "footprint_stats.json")
    li <- readObject (out </> "lidar_stats.json")
    let stats = sub "stats" nar
        release = case KM.lookup "release" nar of
            Just (String r) -> r
            _ -> ""
        row u =
            let rid = u.registryId.text
                s = sub rid stats
                n k = int k s
                fpN = int rid fp
                liN = int rid li
                ready = case (n "addresses", fpN, liN) of
                    (Just a, Just f, Just l) | a > 0 && f > 0 && l > 0 -> "Yes"
                    _ -> "No"
             in [rid, u.name, u.wave, release, cell (n "addresses"), cell (n "residential"), cell (n "locations"), cell (n "residential_locations"), cell fpN, cell liN, ready]
        header = ["Registry ID", "Municipality / unit", "Wave", "NAR release", "NAR addresses", "NAR residential addresses", "NAR buildings", "NAR residential buildings", "Footprints (Microsoft)", "HRDEM LiDAR tiles", "Ready for P2"]
        path = out </> "manifest.csv"
    BL.writeFile path (toLazyByteString (foldMap (csvLine . map encodeUtf8) (header : map row us)))
    pure path
  where
    sub k o = case KM.lookup (Key.fromText k) o of
        Just (Object s) -> s
        _ -> KM.empty
    int k o = case KM.lookup (Key.fromText k) o of
        Just (Number v) -> toBoundedInteger v :: Maybe Int
        _ -> Nothing
    cell = maybe "" (T.pack . show)

readObject :: FilePath -> IO (KM.KeyMap Value)
readObject p = do
    exists <- doesFileExist p
    if not exists
        then pure KM.empty
        else do
            raw <- BS.readFile p
            pure $ case eitherDecodeStrict' raw of
                Right (Object o) -> o
                _ -> KM.empty
