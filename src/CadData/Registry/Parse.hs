{- | Reading @config/units.csv@ and the lookups built from it.

The file has a header row with at least @registry_id, unit, prov, wave,
csd_codes@ (columns found by name, so order may change). @csd_codes@ is a
semicolon-separated list. Unit names may be quoted (for example
@"Kenora, Unorganized"@).
-}
module CadData.Registry.Parse
    ( csdToUnit
    , parseCsv
    , parseRegistry
    , readRegistryFile
    , selectUnits
    , unitDirName
    ) where

import CadData.Registry.Types (CsdCode (..), RegistryError (..), RegistryId (..), Unit (..))
import Data.ByteString qualified as BS
import Data.Char (isAlphaNum, isSpace)
import Data.Functor (($>))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)
import Data.Void (Void)
import Text.Megaparsec (Parsec, anySingleBut, eof, errorBundlePretty, many, parse, sepBy1, sepEndBy, takeWhileP, try, (<|>))
import Text.Megaparsec.Char (char, eol, string)

type Parser = Parsec Void Text

-- | RFC 4180 style CSV: quoted fields may hold commas, newlines and doubled quotes. Blank lines are dropped.
parseCsv :: FilePath -> Text -> Either RegistryError [[Text]]
parseCsv path src = case parse (csvFile <* eof) path (T.dropWhile (== '\xFEFF') src) of
    Left bundle -> Left (RegistrySyntax (T.pack (errorBundlePretty bundle)))
    Right rows -> Right (filter (/= [""]) rows)
  where
    csvFile :: Parser [[Text]]
    csvFile = record `sepEndBy` eol
    record = field `sepBy1` char ','
    field = quoted <|> bare
    quoted = char '"' *> (T.pack <$> many (anySingleBut '"' <|> try (string "\"\"" $> '"'))) <* char '"'
    bare = takeWhileP (Just "field") (\c -> c /= ',' && c /= '"' && c /= '\n' && c /= '\r')

-- | Read and parse a registry file as UTF-8, whatever the system locale.
readRegistryFile :: FilePath -> IO (Either RegistryError [Unit])
readRegistryFile path = parseRegistry path . decodeUtf8With lenientDecode <$> BS.readFile path

-- | All units in file order.
parseRegistry :: FilePath -> Text -> Either RegistryError [Unit]
parseRegistry path src = do
    rows <- parseCsv path src
    case rows of
        [] -> Left (RegistryMissingColumn "registry_id")
        header : body -> do
            let idx = Map.fromList (zip (map T.strip header) [0 :: Int ..])
                col c = maybe (Left (RegistryMissingColumn c)) Right (Map.lookup c idx)
            iId <- col "registry_id"
            iName <- col "unit"
            iProv <- col "prov"
            iWave <- col "wave"
            iCsd <- col "csd_codes"
            let toUnit (lineNo, cells) = do
                    let cell i = case drop i cells of
                            v : _ -> Right (T.strip v)
                            [] -> Left (RegistryBadRow lineNo "too few columns")
                    rid <- cell iId
                    nm <- cell iName
                    pv <- cell iProv
                    wv <- cell iWave
                    cs <- cell iCsd
                    if T.null rid
                        then Left (RegistryBadRow lineNo "empty registry_id")
                        else
                            Right
                                Unit
                                    { registryId = RegistryId{text = rid}
                                    , name = nm
                                    , prov = T.toUpper pv
                                    , wave = wv
                                    , csdCodes = [CsdCode{text = c} | c <- map T.strip (T.splitOn ";" cs), not (T.null c)]
                                    }
            traverse toUnit (zip [2 ..] body)

{- | Keep only the given registry IDs (file order is kept). 'Nothing' keeps every unit.
Unknown IDs are an error rather than silently ignored.
-}
selectUnits :: Maybe [RegistryId] -> [Unit] -> Either RegistryError [Unit]
selectUnits Nothing us = Right us
selectUnits (Just ids) us
    | null unknown = Right [u | u <- us, Set.member u.registryId wanted]
    | otherwise = Left (RegistryUnknownUnits [i.text | i <- unknown])
  where
    wanted = Set.fromList ids
    known = Set.fromList [u.registryId | u <- us]
    unknown = filter (`Set.notMember` known) ids

-- | Each CSD belongs to the first unit (in file order, most advanced wave first) that lists it.
csdToUnit :: [Unit] -> Map CsdCode RegistryId
csdToUnit us = Map.fromListWith (\_new old -> old) [(c, u.registryId) | u <- us, c <- u.csdCodes]

{- | Output folder name, @<id>_<name>@, with every character other than letters,
digits, space, @-@ and @_@ replaced by @_@ (same rule as the Python prototype).
-}
unitDirName :: Unit -> FilePath
unitDirName u = T.unpack (u.registryId.text <> "_" <> T.dropAround isSpace (T.map safe u.name))
  where
    safe ch
        | isAlphaNum ch || ch `elem` [' ', '-', '_'] = ch
        | otherwise = '_'
