-- | Registry units: the municipalities and regions HomeIQ ingests, one row of @config/units.csv@ each.
module CadData.Registry.Types
    ( CsdCode (..)
    , RegistryError (..)
    , RegistryId (..)
    , Unit (..)
    ) where

import Data.Text (Text)

-- | Registry identifier such as @R001@.
newtype RegistryId = RegistryId {text :: Text}
    deriving stock (Eq, Ord, Show)

-- | Statistics Canada census subdivision code, seven digits (for example @4806016@, Calgary).
newtype CsdCode = CsdCode {text :: Text}
    deriving stock (Eq, Ord, Show)

data Unit = Unit
    { registryId :: !RegistryId
    , name :: !Text
    , prov :: !Text
    -- ^ Two-letter province or territory code.
    , wave :: !Text
    , csdCodes :: ![CsdCode]
    -- ^ Census subdivisions that make up the unit, in registry order.
    }
    deriving stock (Eq, Show)

data RegistryError
    = -- | The file is not well-formed CSV (megaparsec error with line and column).
      RegistrySyntax Text
    | -- | Required column (by header name) is absent.
      RegistryMissingColumn Text
    | -- | Line number and reason.
      RegistryBadRow Int Text
    | -- | Registry IDs asked for on the command line that are not in the file.
      RegistryUnknownUnits [Text]
    deriving stock (Eq, Show)
