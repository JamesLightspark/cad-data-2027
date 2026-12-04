-- | Registry units in the database: import from @config/units.csv@, list.
module CadData.Db.Registry
    ( ImportSummary (..)
    , importUnits
    , listUnits
    ) where

import CadData.Db.Models qualified as M
import CadData.Registry.Types (CsdCode (..), RegistryId (..), Unit (..))
import Control.Monad (forM)
import Data.Time (UTCTime)
import Database.Persist (Entity (..), Filter, SelectOpt (Asc), deleteWhere, getBy, insert, insertMany_, replace, selectList, (==.))

data ImportSummary = ImportSummary
    { inserted :: !Int
    , updated :: !Int
    , csds :: !Int
    }
    deriving stock (Eq, Show)

{- | Insert new units and update existing ones (matched on registry ID); each
unit's CSD list is replaced. Units absent from the file are left alone.
-}
importUnits :: UTCTime -> [Unit] -> M.SqlPersistT' ImportSummary
importUnits now us = do
    results <- forM us $ \u -> do
        let row = M.Unit{M.unitRegistryId = u.registryId.text, M.unitName = u.name, M.unitProv = u.prov, M.unitWave = u.wave, M.unitUpdatedAt = now}
        existing <- getBy (M.UniqueRegistryId u.registryId.text)
        (key, isNew) <- case existing of
            Just (Entity k _) -> replace k row >> pure (k, False)
            Nothing -> (\k -> (k, True)) <$> insert row
        deleteWhere [M.UnitCsdUnit ==. key]
        insertMany_ [M.UnitCsd{M.unitCsdUnit = key, M.unitCsdCsdCode = c.text, M.unitCsdPosition = i} | (i, c) <- zip [0 ..] u.csdCodes]
        pure (isNew, length u.csdCodes)
    pure
        ImportSummary
            { inserted = length [() | (True, _) <- results]
            , updated = length [() | (False, _) <- results]
            , csds = sum (map snd results)
            }

-- | Units in registry-ID order with their CSD codes.
listUnits :: M.SqlPersistT' [Unit]
listUnits = do
    rows <- selectList ([] :: [Filter M.Unit]) [Asc M.UnitRegistryId]
    forM rows $ \(Entity k u) -> do
        cs <- selectList [M.UnitCsdUnit ==. k] [Asc M.UnitCsdPosition]
        pure
            Unit
                { registryId = RegistryId{text = M.unitRegistryId u}
                , name = M.unitName u
                , prov = M.unitProv u
                , wave = M.unitWave u
                , csdCodes = [CsdCode{text = M.unitCsdCsdCode c} | Entity _ c <- cs]
                }
