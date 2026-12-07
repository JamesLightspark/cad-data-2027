{- | Address standardization: phase 2 @Address_ProcessFormat@ and phase 7
@Full Address Cleaning@.

Both sides of a match are reduced to the same "full address" key:

* text is upper-cased, accents and punctuation removed, spaces collapsed;
* street types are expanded to one canonical word (ST, STR -> STREET;
  BOUL, BLVD -> BOULEVARD; CH -> CHEMIN ...), English and French;
* directions become N, S, E, W, NE, NW, SE, SW (NORTH, NORD, OUEST, NO ...);
* the key is @civic|name|type|direction@.

Free-text addresses ("12-345 Main St W", "1200 boul. Saint-Laurent") are
parsed into those parts: a leading unit and civic number, a French type before
the name or an English type after it, and a trailing direction.
-}
module CadData.Address.Standardize
    ( Address (..)
    , canonicalDirection
    , canonicalType
    , fullKey
    , looseKey
    , normalize
    , parseFreeText
    , standardize
    ) where

import Data.Char (isAlphaNum, isDigit)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T

data Address = Address
    { unitNo :: !Text
    , civic :: !Text
    , streetName :: !Text
    , streetType :: !Text
    , direction :: !Text
    }
    deriving stock (Eq, Show)

-- | Upper case, accents stripped, punctuation (other than hyphen) to spaces, single spaces.
normalize :: Text -> Text
normalize = T.unwords . T.words . T.map (clean . unaccent) . T.toUpper
  where
    clean c
        | isAlphaNum c || c == '-' = c
        | otherwise = ' '

-- | Accented capitals used in Canadian addresses to their base letter.
unaccent :: Char -> Char
unaccent c = Map.findWithDefault c c accents

accents :: Map Char Char
accents =
    Map.fromList
        [ (a, b)
        | (b, as) <- [('A', "ÀÁÂÃÄÅ"), ('C', "Ç"), ('E', "ÈÉÊË"), ('I', "ÌÍÎÏ"), ('N', "Ñ"), ('O', "ÒÓÔÕÖ"), ('U', "ÙÚÛÜ"), ('Y', "ÝŸ")]
        , a <- as
        ]

-- | Name tokens written several ways: SAINT/ST, SAINTE/STE, MOUNT/MT (also as hyphenated prefixes).
nameToken :: Text -> Text
nameToken t = case T.splitOn "-" t of
    [w] -> word w
    ws -> T.intercalate "-" (map word ws)
  where
    word w = case w of
        "ST" -> "SAINT"
        "STE" -> "SAINTE"
        "MT" -> "MOUNT"
        _ -> w

-- | Street name as compared: name tokens unified; for French types, a leading article dropped.
nameKey :: Text -> [Text] -> Text
nameKey ty ts = T.unwords (map nameToken (if ty `elem` frenchTypes then dropArticle ts else ts))

dropArticle :: [Text] -> [Text]
dropArticle ts = case ts of
    "DE" : "LA" : more@(_ : _) -> more
    "DE" : "L" : more@(_ : _) -> more
    a : more@(_ : _) | a `elem` ["DU", "DES", "DE", "D", "LA", "LE", "LES"] -> more
    _ -> ts

typeTable :: Map Text Text
typeTable =
    Map.fromList
        [ (a, full)
        | (full, abbrs) <-
            [ ("STREET", ["ST", "STR", "STREET"])
            , ("AVENUE", ["AVE", "AV", "AVENUE"])
            , ("ROAD", ["RD", "ROAD"])
            , ("DRIVE", ["DR", "DRV", "DRIVE"])
            , ("BOULEVARD", ["BLVD", "BOUL", "BL", "BOULEVARD"])
            , ("CRESCENT", ["CRES", "CR", "CRESC", "CRESCENT"])
            , ("COURT", ["CRT", "CT", "COURT"])
            , ("PLACE", ["PL", "PLACE"])
            , ("LANE", ["LN", "LANE"])
            , ("WAY", ["WAY"])
            , ("TERRACE", ["TERR", "TER", "TERRACE"])
            , ("CIRCLE", ["CIR", "CIRCLE"])
            , ("TRAIL", ["TRL", "TR", "TRAIL"])
            , ("PARKWAY", ["PKY", "PKWY", "PARKWAY"])
            , ("HIGHWAY", ["HWY", "HIGHWAY"])
            , ("SQUARE", ["SQ", "SQUARE"])
            , ("GATE", ["GATE"])
            , ("GROVE", ["GROVE", "GR"])
            , ("HEIGHTS", ["HTS", "HEIGHTS"])
            , ("POINT", ["PT", "POINT"])
            , ("CLOSE", ["CL", "CLOSE"])
            , ("MEWS", ["MEWS"])
            , ("LINE", ["LINE"])
            , ("ROW", ["ROW"])
            , ("VIEW", ["VIEW"])
            , ("RIDGE", ["RDGE", "RIDGE"])
            , ("GARDENS", ["GDNS", "GARDENS"])
            , ("BAY", ["BAY"])
            , ("COVE", ["COVE"])
            , ("LINK", ["LINK"])
            , ("LANDING", ["LANDNG", "LANDING"])
            , ("COMMON", ["COMMON"])
            , ("GREEN", ["GREEN"])
            , ("PATH", ["PATH"])
            , ("WALK", ["WALK"])
            , ("PARK", ["PK", "PARK"])
            , ("PLAZA", ["PLAZA"])
            , ("CONCESSION", ["CONC", "CONCESSION"])
            , ("SIDEROAD", ["SDRD", "SIDEROAD"])
            , ("RUE", ["RUE"])
            , ("CHEMIN", ["CH", "CHEMIN"])
            , ("MONTEE", ["MONTEE", "MTEE"])
            , ("RANG", ["RANG"])
            , ("ROUTE", ["RTE", "ROUTE"])
            , ("PROMENADE", ["PROM", "PROMENADE"])
            , ("COTE", ["COTE"])
            , ("IMPASSE", ["IMP", "IMPASSE"])
            , ("CARRE", ["CAR", "CARRE"])
            , ("CROISSANT", ["CROIS", "CROISSANT"])
            , ("ALLEE", ["ALLEE"])
            , ("PLACE", ["PLACE"])
            ]
        , a <- abbrs
        ]

-- | French types come before the street name; English after.
frenchTypes :: [Text]
frenchTypes = ["RUE", "CHEMIN", "MONTEE", "RANG", "ROUTE", "PROMENADE", "COTE", "IMPASSE", "CARRE", "CROISSANT", "ALLEE", "BOULEVARD", "AVENUE", "PLACE"]

canonicalType :: Text -> Text
canonicalType t = Map.findWithDefault n n typeTable
  where
    n = normalize t

directionTable :: Map Text Text
directionTable =
    Map.fromList
        [ ("N", "N"), ("NORTH", "N"), ("NORD", "N")
        , ("S", "S"), ("SOUTH", "S"), ("SUD", "S")
        , ("E", "E"), ("EAST", "E"), ("EST", "E")
        , ("W", "W"), ("WEST", "W"), ("O", "W"), ("OUEST", "W")
        , ("NE", "NE"), ("NORTHEAST", "NE"), ("NORD-EST", "NE")
        , ("NW", "NW"), ("NORTHWEST", "NW"), ("NO", "NW"), ("NORD-OUEST", "NW")
        , ("SE", "SE"), ("SOUTHEAST", "SE"), ("SUD-EST", "SE")
        , ("SW", "SW"), ("SOUTHWEST", "SW"), ("SO", "SW"), ("SUD-OUEST", "SW")
        ]

canonicalDirection :: Text -> Text
canonicalDirection d = Map.findWithDefault n n directionTable
  where
    n = normalize d

-- | Standardize structured fields (as in the NAR or a city file with the address format spreadsheet filled in).
standardize :: Text -> Text -> Text -> Text -> Text -> Address
standardize unitT civicT nameT typeT dirT =
    Address
        { unitNo = normalize unitT
        , civic = normalize civicT
        , streetName = nameKey ty (T.words (normalize nameT))
        , streetType = ty
        , direction = if T.null (T.strip dirT) then "" else canonicalDirection dirT
        }
  where
    ty = if T.null (T.strip typeT) then "" else canonicalType typeT

{- | Parse a free-text civic address. Handles "UNIT 5 123 MAIN ST",
"5-123 MAIN ST", "123A MAIN ST W", "1200 BOUL SAINT-LAURENT",
"45 RUE DE LA GAUCHETIERE O".
-}
parseFreeText :: Text -> Address
parseFreeText raw = Address{unitNo = u, civic = c, streetName = nameKey ty nameToks, streetType = ty, direction = dir}
  where
    toks0 = T.words (normalize raw)
    (u, c, rest0) = civicPart toks0
    (dir, rest1) = case reverse rest0 of
        d : more@(_ : _ : _) | Just cd <- Map.lookup d directionTable -> (cd, reverse more)
        _ -> ("", rest0)
    (ty, nameToks) = case rest1 of
        t : more
            | Just full <- Map.lookup t typeTable
            , full `elem` frenchTypes
            , not (null more)
            , not (englishTypeAtEnd more) ->
                (full, more)
        _ -> case reverse rest1 of
            t : more | Just full <- Map.lookup t typeTable, not (null more) -> (full, reverse more)
            _ -> ("", rest1)
    englishTypeAtEnd more = case reverse more of
        t : _ -> Map.member t typeTable && not (Map.findWithDefault "" t typeTable `elem` frenchTypes)
        [] -> False
    civicPart ts = case ts of
        unitWord : n : num : more
            | unitWord `elem` ["UNIT", "APT", "SUITE", "STE", "APP", "APPARTEMENT"] && T.all isAlphaNum n && startsDigit num -> (n, num, more)
        num : more
            | startsDigit num, Just (a, b) <- splitUnit num -> (a, b, more)
            | startsDigit num -> ("", num, more)
        _ -> ("", "", ts)
    startsDigit t = maybe False (isDigit . fst) (T.uncons t)
    splitUnit t = case T.splitOn "-" t of
        [a, b] | not (T.null a) && startsDigit b -> Just (a, b)
        _ -> Nothing

-- | @civic|name|type|direction@.
fullKey :: Address -> Text
fullKey a = T.intercalate "|" [a.civic, a.streetName, a.streetType, a.direction]

-- | Civic and name only, for a second-chance match when type or direction is missing on one side.
looseKey :: Address -> Text
looseKey a = T.intercalate "|" [a.civic, a.streetName]
