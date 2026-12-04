{- | Versioned SQL functions, created idempotently at startup ('conditionDb'),
with typed wrappers. A changed function gets a new version suffix rather than
being altered in place, so older callers keep working.
-}
module CadData.Db.Conditioning
    ( LatestOutput (..)
    , NarLatest (..)
    , conditionDb
    , latestNar
    , latestOutputs
    , unitBBox
    ) where

import CadData.Geo.BBox (BBox (..))
import Data.Text (Text)
import Data.Time (UTCTime)
import Database.Persist.Sql (Single (..), SqlPersistT, rawExecute, rawSql, toPersistValue)

-- | Latest NAR output per unit (@cad.cad_latest_nar_v1@).
data NarLatest = NarLatest
    { registryId :: !Text
    , unitName :: !Text
    , wave :: !Text
    , release :: !Text
    , addresses :: !Int
    , residential :: !Int
    , locations :: !Int
    , residentialLocations :: !Int
    , noCoords :: !Int
    , createdAt :: !UTCTime
    }
    deriving stock (Eq, Show)

-- | Latest output of each kind per unit (@cad.cad_latest_outputs_v1@).
data LatestOutput = LatestOutput
    { registryId :: !Text
    , kind :: !Text
    , items :: !Int
    , path :: !Text
    , createdAt :: !UTCTime
    }
    deriving stock (Eq, Show)

functions :: [Text]
functions =
    [ "CREATE OR REPLACE FUNCTION cad.cad_latest_outputs_v1()\n\
      \RETURNS TABLE (registry_id text, kind text, items bigint, path text, created_at timestamptz)\n\
      \LANGUAGE sql STABLE AS $$\n\
      \  SELECT DISTINCT ON (u.id, o.kind) u.registry_id, o.kind, o.items::bigint, o.path, o.created_at\n\
      \  FROM cad.unit u JOIN cad.unit_output o ON o.unit = u.id\n\
      \  ORDER BY u.id, o.kind, o.created_at DESC, o.id DESC\n\
      \$$"
    , "CREATE OR REPLACE FUNCTION cad.cad_latest_nar_v1()\n\
      \RETURNS TABLE (registry_id text, unit_name text, wave text, release text,\n\
      \               addresses bigint, residential bigint, locations bigint,\n\
      \               residential_locations bigint, no_coords bigint, created_at timestamptz)\n\
      \LANGUAGE sql STABLE AS $$\n\
      \  SELECT * FROM (\n\
      \    SELECT DISTINCT ON (u.id)\n\
      \           u.registry_id, u.name, u.wave, s.release,\n\
      \           o.items::bigint, n.residential::bigint, n.locations::bigint,\n\
      \           n.residential_locations::bigint, n.no_coords::bigint, o.created_at\n\
      \    FROM cad.unit u\n\
      \    JOIN cad.unit_output o ON o.unit = u.id AND o.kind = 'addresses_nar'\n\
      \    JOIN cad.source s ON s.id = o.source\n\
      \    JOIN cad.nar_unit_stats n ON n.output = o.id\n\
      \    ORDER BY u.id, o.created_at DESC, o.id DESC\n\
      \  ) latest\n\
      \  ORDER BY registry_id\n\
      \$$"
    , "CREATE OR REPLACE FUNCTION cad.cad_unit_bbox_v1(p_registry_id text)\n\
      \RETURNS TABLE (min_lon double precision, min_lat double precision,\n\
      \               max_lon double precision, max_lat double precision)\n\
      \LANGUAGE sql STABLE AS $$\n\
      \  SELECT n.min_lon, n.min_lat, n.max_lon, n.max_lat\n\
      \  FROM cad.unit u\n\
      \  JOIN cad.unit_output o ON o.unit = u.id AND o.kind = 'addresses_nar'\n\
      \  JOIN cad.nar_unit_stats n ON n.output = o.id\n\
      \  WHERE u.registry_id = p_registry_id AND n.min_lon IS NOT NULL\n\
      \  ORDER BY o.created_at DESC, o.id DESC\n\
      \  LIMIT 1\n\
      \$$"
    ]

conditionDb :: SqlPersistT IO ()
conditionDb = mapM_ (\sql -> rawExecute sql []) functions

latestNar :: SqlPersistT IO [NarLatest]
latestNar = map toRow <$> rawSql "SELECT * FROM cad.cad_latest_nar_v1()" []
  where
    toRow ((Single rid, Single nm, Single wv, Single rel), (Single a, Single r, Single l, Single rl, Single nc), Single at) =
        NarLatest
            { registryId = rid
            , unitName = nm
            , wave = wv
            , release = rel
            , addresses = a
            , residential = r
            , locations = l
            , residentialLocations = rl
            , noCoords = nc
            , createdAt = at
            }

latestOutputs :: SqlPersistT IO [LatestOutput]
latestOutputs = map toRow <$> rawSql "SELECT * FROM cad.cad_latest_outputs_v1()" []
  where
    toRow (Single rid, Single k, Single n, Single p, Single at) = LatestOutput{registryId = rid, kind = k, items = n, path = p, createdAt = at}

-- | Bounding box of the unit's latest NAR addresses, if any.
unitBBox :: Text -> SqlPersistT IO (Maybe BBox)
unitBBox rid = do
    rows <- rawSql "SELECT * FROM cad.cad_unit_bbox_v1(?)" [toPersistValue rid]
    pure $ case rows of
        (Single a, Single b, Single c, Single d) : _ -> Just BBox{minLon = a, minLat = b, maxLon = c, maxLat = d}
        [] -> Nothing
