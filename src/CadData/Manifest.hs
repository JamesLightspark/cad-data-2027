{- | @manifest.csv@: one row per registry unit with the counts from every step,
ready to paste into the HomeIQ City Registry sheet. The first eleven columns
are the prototype's; the rest cover phases 2 to 7.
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
import Data.Scientific (toBoundedInteger, toRealFloat)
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
    odb <- readObject (out </> "odb_stats.json")
    loc <- readObject (out </> "address_stats.json")
    mat <- readObject (out </> "match_stats.json")
    blk <- readObject (out </> "lidar_block_stats.json")
    eg <- readObject (out </> "energuide_stats.json")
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
                odbN = int rid odb
                ms = sub rid mat
                matched = (+) <$> int "inside" ms <*> int "near" ms
                bk = sub rid blk
                egN = int "audits" (sub rid eg)
                pct a b = case (a, b) of
                    (Just x, Just y) | y > 0 -> T.pack (show (round (100 * fromIntegral x / fromIntegral y :: Double) :: Int)) <> "%"
                    _ -> ""
                spacing = case KM.lookup "median_spacing_m" (sub rid loc) of
                    Just (Number v) -> T.pack (show (round (toRealFloat v :: Double) :: Int))
                    _ -> ""
                complete = case (n "addresses", matched, int "covered" bk, egN) of
                    (Just a, Just m, Just c, Just e) | a > 0 && m > 0 && c > 0 && e > 0 -> "Yes"
                    _ -> "No"
             in [rid, u.name, u.wave, release, cell (n "addresses"), cell (n "residential"), cell (n "locations"), cell (n "residential_locations"), cell fpN, cell liN, ready]
                    <> [cell odbN, spacing, cell matched, pct matched (int "addresses" ms), cell (int "covered" bk), pct (int "covered" bk) (int "locations" bk), cell egN, complete]
        header =
            ["Registry ID", "Municipality / unit", "Wave", "NAR release", "NAR addresses", "NAR residential addresses", "NAR buildings", "NAR residential buildings", "Footprints (Microsoft)", "HRDEM LiDAR tiles", "Ready for P2"]
                <> ["Footprints (ODB)", "Median address spacing (m)", "Addresses matched to footprints", "Matched %", "Locations in LiDAR blocks", "LiDAR block coverage %", "EnerGuide training audits", "Data complete (P1-P7)"]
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
