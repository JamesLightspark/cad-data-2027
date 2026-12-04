{- | Database access: a connection pool on PostgreSQL, owned tables in schema @cad@.

Every transaction run through 'runDb' sets @search_path@ to @cad, public@, so
Persistent's unqualified table names resolve to the owned schema.
-}
module CadData.Db
    ( DbError (..)
    , runDb
    , setupDb
    , withDb
    ) where

import CadData.Db.Conditioning (conditionDb)
import CadData.Db.Models (migrateOwned)
import Control.Exception (SomeAsyncException, SomeException, fromException, throwIO, try)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Logger (runNoLoggingT)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Text qualified as T
import Database.Persist.Postgresql (withPostgresqlPool)
import Database.Persist.Sql (ConnectionPool, SqlPersistT, rawExecute, runMigrationQuiet, runSqlPool)

newtype DbError = DbError {message :: Text}
    deriving stock (Eq, Show)

{- | Open a small pool (libpq connection string or URL), run the action, close the pool.
Database exceptions become 'DbError'; asynchronous exceptions are rethrown.
-}
withDb :: ByteString -> (ConnectionPool -> IO a) -> IO (Either DbError a)
withDb conn act = do
    r <- try (runNoLoggingT (withPostgresqlPool conn 4 (liftIO . act)))
    case r of
        Right a -> pure (Right a)
        Left (e :: SomeException)
            | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
            | otherwise -> pure (Left DbError{message = T.pack (show e)})

runDb :: ConnectionPool -> SqlPersistT IO a -> IO a
runDb pool act = runSqlPool (rawExecute "SET LOCAL search_path TO cad, public; SET LOCAL client_min_messages TO warning" [] >> act) pool

-- | Create the schema, migrate owned tables and (re)create stored functions. Idempotent.
setupDb :: ConnectionPool -> IO [Text]
setupDb pool = do
    runSqlPool (rawExecute "SET LOCAL client_min_messages TO warning; CREATE SCHEMA IF NOT EXISTS cad" []) pool
    applied <- runDb pool (runMigrationQuiet migrateOwned)
    runDb pool conditionDb
    pure applied
