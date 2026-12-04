-- | Helpers for database tests: they run only when CAD_TEST_DATABASE_URL is set,
-- each on a freshly created schema "cad" (dropped first).
module CadData.TestDb
    ( dbIt
    ) where

import CadData.Db (setupDb, withDb)
import Data.ByteString.Char8 qualified as BC
import Database.Persist.Sql (ConnectionPool, rawExecute, runSqlPool)
import System.Environment (lookupEnv)
import Test.Hspec (SpecWith, expectationFailure, it, pendingWith, runIO)

dbIt :: String -> (ConnectionPool -> IO ()) -> SpecWith ()
dbIt label act = do
    conn <- runIO (lookupEnv "CAD_TEST_DATABASE_URL")
    it label $ case conn of
        Nothing -> pendingWith "set CAD_TEST_DATABASE_URL to run"
        Just c -> do
            r <- withDb (BC.pack c) $ \pool -> do
                runSqlPool (rawExecute "SET LOCAL client_min_messages TO warning; DROP SCHEMA IF EXISTS cad CASCADE" []) pool
                _ <- setupDb pool
                act pool
            either (expectationFailure . show) pure r
