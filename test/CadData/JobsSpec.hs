module CadData.JobsSpec (spec) where

import CadData.Commands (Env (..), StepKind (..), StepRequest (..), stepRequest)
import CadData.Db (runDb)
import CadData.Jobs (JobView (..), claimNext, enqueue, getJob, listJobs, newRunning, requeueRunning, runWorkers)
import CadData.TestDb (dbIt)
import Control.Concurrent.Async (forConcurrently)
import Data.List (nub, sort)
import Data.Maybe (isJust)
import Data.Text qualified as T
import Data.Time (getCurrentTime)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, shouldBe, shouldSatisfy)

testEnv :: Env
testEnv = Env{registryPath = "config/units.csv", cacheDir = "/nonexistent-cache", pool = Nothing, logLine = const (pure ())}

spec :: Spec
spec = describe "CadData.Jobs (PostgreSQL)" $ do
    dbIt "runs queued jobs to done or failed and stores the outcome" $ \pool ->
        withSystemTempDirectory "jobs" $ \dir -> do
            now <- getCurrentTime
            ok <- runDb pool (enqueue now (stepRequest StepManifest dir))
            bad <- runDb pool (enqueue now ((stepRequest StepNar dir){zipFile = Just (dir </> "missing.zip"), units = Just ["R001"]}))
            running <- newRunning
            runWorkers testEnv{pool = Just pool} pool running 2 True
            Just okJob <- runDb pool (getJob ok)
            Just badJob <- runDb pool (getJob bad)
            (okJob.kind, okJob.status, okJob.attempts) `shouldBe` ("manifest", "done", 1)
            okJob.result `shouldBe` Just (T.pack ("wrote " <> dir </> "manifest.csv"))
            (badJob.kind, badJob.status) `shouldBe` ("nar", "failed")
            badJob.lastError `shouldSatisfy` maybe False ("nar: " `T.isPrefixOf`)
            okJob.finishedAt `shouldSatisfy` isJust
    dbIt "never hands the same job to two concurrent claimers" $ \pool -> do
        now <- getCurrentTime
        ids <- mapM (const (runDb pool (enqueue now (stepRequest StepManifest "x")))) [1 :: Int .. 30]
        let drainOne acc = do
                t <- getCurrentTime
                r <- runDb pool (claimNext t)
                maybe (pure acc) (\(i, _) -> drainOne (i : acc)) r
        claimed <- concat <$> forConcurrently [1 :: Int .. 6] (const (drainOne []))
        (length claimed, length (nub claimed), sort claimed) `shouldBe` (30, 30, sort ids)
    dbIt "requeues jobs left running" $ \pool -> do
        now <- getCurrentTime
        i <- runDb pool (enqueue now (stepRequest StepManifest "x"))
        _ <- runDb pool (claimNext now)
        n <- runDb pool requeueRunning
        js <- runDb pool (listJobs 10)
        (n, map (\j -> (j.jobId, j.status)) js) `shouldBe` (1, [(i, "queued")])
