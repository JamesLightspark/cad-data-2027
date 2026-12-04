{-# LANGUAGE FieldSelectors #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-missing-export-lists #-}

{- | Owned Persistent models, generated from @config/models/cad.persistentmodels@.

Field selectors are switched back on here because Persistent's generated code
uses them; elsewhere fields are read with record dot syntax.
-}
module CadData.Db.Models where

import Data.Text (Text)
import Data.Time (UTCTime)
import Database.Persist.Sql (SqlPersistT)
import Database.Persist.Quasi (lowerCaseSettings)
import Database.Persist.TH (mkMigrate, mkPersist, persistFileWith, share, sqlSettings)

share [mkPersist sqlSettings, mkMigrate "migrateOwned"] $(persistFileWith lowerCaseSettings "config/models/cad.persistentmodels")

-- | Shorthand for database actions in IO.
type SqlPersistT' = SqlPersistT IO
