-- | Per-unit statistics files (@<out>/<name>.json@), merged across runs so per-province or per-unit runs accumulate.
module CadData.Stats
    ( mergeUnitStats
    ) where

import Data.Aeson (Value (..), eitherDecodeStrict', encode)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Text (Text)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))

-- | Set each unit's entry in @<out>/<file>@, keeping other units' entries.
mergeUnitStats :: FilePath -> FilePath -> [(Text, Value)] -> IO ()
mergeUnitStats out file entries = do
    let p = out </> file
    exists <- doesFileExist p
    prev <-
        if exists
            then either (const KM.empty) asObject . eitherDecodeStrict' <$> BS.readFile p
            else pure KM.empty
    createDirectoryIfMissing True out
    BL.writeFile p (encode (Object (foldr (\(k, v) m -> KM.insert (Key.fromText k) v m) prev entries)))
  where
    asObject v = case v of
        Object o -> o
        _ -> KM.empty
