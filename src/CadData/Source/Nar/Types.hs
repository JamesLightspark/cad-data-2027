-- | Types for StatCan National Address Register (NAR) ingestion.
module CadData.Source.Nar.Types
    ( LocKey (..)
    , LocationHit (..)
    , NarError (..)
    , NarSummary (..)
    , UnitStats (..)
    , emptyStats
    ) where

import CadData.Archive.Zip (ZipError)
import CadData.Geo.BBox (BBox)
import CadData.Registry.Types (RegistryId)
import Data.ByteString.Short (ShortByteString)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Word (Word64)

{- | Compact key for a NAR @LOC_GUID@. Canonical GUIDs (8-4-4-4-12 hex) pack into
two words; the case is kept so keys compare exactly like the original strings.
Anything else is kept as raw bytes.
-}
data LocKey
    = LocGuidLower !Word64 !Word64
    | LocGuidUpper !Word64 !Word64
    | LocRaw !ShortByteString
    deriving stock (Eq, Ord, Show)

-- | A location (building point) inside a target CSD.
data LocationHit = LocationHit
    { unitIx :: !Int
    -- ^ Index into the selected units.
    , csd :: !ShortByteString
    , hitLat :: !ShortByteString
    , hitLon :: !ShortByteString
    -- ^ @BG_LATITUDE@ / @BG_LONGITUDE@ as published (may be empty).
    }
    deriving stock (Eq, Show)

-- | Per-unit counts; same keys as the prototype's @nar_stats.json@.
data UnitStats = UnitStats
    { addresses :: !Int
    , residential :: !Int
    -- ^ Addresses whose @BU_USE@ is 1 or 2.
    , noCoords :: !Int
    , locations :: !Int
    -- ^ Distinct @LOC_GUID@ (buildings).
    , residentialLocations :: !Int
    }
    deriving stock (Eq, Show)

emptyStats :: UnitStats
emptyStats = UnitStats{addresses = 0, residential = 0, noCoords = 0, locations = 0, residentialLocations = 0}

data NarSummary = NarSummary
    { release :: !Text
    , perUnit :: !(Map RegistryId UnitStats)
    , perUnitBox :: !(Map RegistryId BBox)
    -- ^ Bounding box of each unit's addresses with coordinates.
    , locationsKept :: !Int
    -- ^ Target-CSD locations held in memory after pass 1.
    , addressRowsRead :: !Int
    }
    deriving stock (Eq, Show)

data NarError
    = NarZip ZipError
    | -- | No CSV entry for the selected provinces under this folder.
      NarNoEntries Text
    | -- | Entry path and missing column.
      NarMissingColumn Text Text
    | NarUnknownProvince Text
    | NarOutput Text
    deriving stock (Eq, Show)
