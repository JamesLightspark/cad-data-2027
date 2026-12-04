{- | Durable job queue in @cad.job@ and a pool of workers.

Workers claim the oldest queued job with @FOR UPDATE SKIP LOCKED@, so any
number of workers (in one process or several) never run a job twice. Each job
is a 'StepRequest' run through 'runStep'; the outcome is stored on the row
(@result@ or @last_error@). The set of running jobs is kept in a 'TVar' for the
API to show progress.
-}
module CadData.Jobs
    ( JobView (..)
    , Running
    , claimNext
    , enqueue
    , finishJob
    , getJob
    , listJobs
    , newRunning
    , requeueRunning
    , runWorkers
    ) where

import CadData.Commands (Env (..), StepRequest (..), kindName, runStep)
import CadData.Db (runDb)
import CadData.Db.Models qualified as M
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (forConcurrently_)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO)
import Control.Exception (SomeAsyncException, SomeException, fromException, throwIO, try)
import Data.Aeson (ToJSON (..), Value, eitherDecodeStrict', encode, object, (.=))
import Data.ByteString.Lazy qualified as BL
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Time (UTCTime, getCurrentTime)
import Database.Persist (Entity (..), SelectOpt (Desc, LimitTo), get, insert, selectList, update, (=.))
import Database.Persist.Sql (ConnectionPool, Single (..), fromSqlKey, rawSql, toPersistValue, toSqlKey)

-- | Jobs currently running in this process: id to step name.
type Running = TVar (Map Int64 Text)

newRunning :: IO Running
newRunning = newTVarIO Map.empty

data JobView = JobView
    { jobId :: !Int64
    , kind :: !Text
    , status :: !Text
    , attempts :: !Int
    , createdAt :: !UTCTime
    , startedAt :: !(Maybe UTCTime)
    , finishedAt :: !(Maybe UTCTime)
    , result :: !(Maybe Text)
    , lastError :: !(Maybe Text)
    , payload :: !(Maybe Value)
    }
    deriving stock (Eq, Show)

instance ToJSON JobView where
    toJSON j =
        object
            [ "id" .= j.jobId
            , "kind" .= j.kind
            , "status" .= j.status
            , "attempts" .= j.attempts
            , "created_at" .= j.createdAt
            , "started_at" .= j.startedAt
            , "finished_at" .= j.finishedAt
            , "result" .= j.result
            , "error" .= j.lastError
            , "request" .= j.payload
            ]

view :: Entity M.Job -> JobView
view (Entity k j) =
    JobView
        { jobId = fromSqlKey k
        , kind = M.jobKind j
        , status = M.jobStatus j
        , attempts = M.jobAttempts j
        , createdAt = M.jobCreatedAt j
        , startedAt = M.jobStartedAt j
        , finishedAt = M.jobFinishedAt j
        , result = M.jobResult j
        , lastError = M.jobLastError j
        , payload = either (const Nothing) Just (eitherDecodeStrict' (encodeUtf8 (M.jobPayload j)))
        }

enqueue :: UTCTime -> StepRequest -> M.SqlPersistT' Int64
enqueue now r =
    fromSqlKey
        <$> insert
            M.Job
                { M.jobKind = kindName r.step
                , M.jobPayload = decodeUtf8 (BL.toStrict (encode r))
                , M.jobStatus = "queued"
                , M.jobAttempts = 0
                , M.jobCreatedAt = now
                , M.jobStartedAt = Nothing
                , M.jobFinishedAt = Nothing
                , M.jobResult = Nothing
                , M.jobLastError = Nothing
                }

-- | Mark the oldest queued job running and return it; 'Left' if its payload does not parse.
claimNext :: UTCTime -> M.SqlPersistT' (Maybe (Int64, Either Text StepRequest))
claimNext now = do
    rows <-
        rawSql
            "UPDATE cad.job SET status = 'running', started_at = ?, attempts = attempts + 1 \
            \WHERE id = (SELECT id FROM cad.job WHERE status = 'queued' ORDER BY id FOR UPDATE SKIP LOCKED LIMIT 1) \
            \RETURNING id, payload"
            [toPersistValue now]
    pure $ case rows of
        (Single i, Single p) : _ -> Just (i, either (Left . T.pack) Right (eitherDecodeStrict' (encodeUtf8 p)))
        [] -> Nothing

finishJob :: UTCTime -> Int64 -> Either Text Text -> M.SqlPersistT' ()
finishJob now i outcome =
    update (toSqlKey i) $ case outcome of
        Right summary -> [M.JobStatus =. "done", M.JobFinishedAt =. Just now, M.JobResult =. Just summary, M.JobLastError =. Nothing]
        Left err -> [M.JobStatus =. "failed", M.JobFinishedAt =. Just now, M.JobLastError =. Just err]

-- | Jobs left running by a process that stopped go back to the queue. Call before starting workers.
requeueRunning :: M.SqlPersistT' Int
requeueRunning = do
    rows <- rawSql "UPDATE cad.job SET status = 'queued' WHERE status = 'running' RETURNING id" []
    pure (length (rows :: [Single Int64]))

listJobs :: Int -> M.SqlPersistT' [JobView]
listJobs n = map view <$> selectList [] [Desc M.JobId, LimitTo n]

getJob :: Int64 -> M.SqlPersistT' (Maybe JobView)
getJob i = fmap (view . Entity (toSqlKey i)) <$> get (toSqlKey i)

{- | Run @n@ workers. With @drain@, each stops when the queue is empty;
otherwise they poll every two seconds until the process stops.
-}
runWorkers :: Env -> ConnectionPool -> Running -> Int -> Bool -> IO ()
runWorkers env pool running n drain = forConcurrently_ [1 .. max 1 n] worker
  where
    worker :: Int -> IO ()
    worker w = do
        now <- getCurrentTime
        next <- runDb pool (claimNext now)
        case next of
            Nothing
                | drain -> pure ()
                | otherwise -> threadDelay 2000000 >> worker w
            Just (i, parsed) -> do
                let label = either (const "?") (\r -> kindName r.step) parsed
                atomically (modifyTVar' running (Map.insert i label))
                env.logLine ("worker " <> tshow w <> ": job " <> tshow i <> " (" <> label <> ") started")
                outcome <- case parsed of
                    Left e -> pure (Left ("bad payload: " <> e))
                    Right r -> guarded (runStep env r)
                done <- getCurrentTime
                runDb pool (finishJob done i outcome)
                atomically (modifyTVar' running (Map.delete i))
                env.logLine ("worker " <> tshow w <> ": job " <> tshow i <> " " <> either ("failed: " <>) ("done: " <>) outcome)
                worker w
    -- An unexpected exception fails the job, not the worker.
    guarded act = do
        r <- try act
        case r of
            Right v -> pure v
            Left (e :: SomeException)
                | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
                | otherwise -> pure (Left (T.pack (show e)))

tshow :: (Show a) => a -> Text
tshow = T.pack . show
