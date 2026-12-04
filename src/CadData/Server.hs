{-# LANGUAGE FieldSelectors #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wno-missing-export-lists #-}
{-# OPTIONS_GHC -Wno-unused-top-binds #-}

{- | JSON API over the registry, run history and job queue (Yesod).

> GET  /api/units            units with their latest NAR counts
> GET  /api/units/#Text      one unit, with its CSDs and NAR bounding box
> GET  /api/jobs             latest 100 jobs
> POST /api/jobs             enqueue a StepRequest; answers {"id": n}
> GET  /api/jobs/#Int64      one job
> GET  /api/manifest.csv     manifest for the registry sheet (regenerated)
> GET  /api/settings         output folder used for queued steps
> GET  /                     status page (web/dist, built with Vite)

Every endpoint has a @cad-cli@ equivalent.
-}
module CadData.Server where

import CadData.Commands (Env (..), StepRequest (..))
import CadData.Db (runDb)
import CadData.Db.Conditioning (LatestOutput (..), NarLatest (..), latestNar, latestOutputs, unitBBox)
import CadData.Db.Registry (listUnits)
import CadData.Geo.BBox qualified as BBox
import CadData.Jobs (Running, enqueue, getJob, listJobs)
import CadData.Manifest (writeManifest)
import CadData.Registry.Types (CsdCode (..), RegistryId (..), Unit (..))
import Control.Concurrent.STM (readTVarIO)
import Data.ByteString qualified as BS
import Data.Int (Int64)
import Data.Aeson.Key qualified as Key
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (getCurrentTime)
import Database.Persist.Sql (ConnectionPool)
import Network.HTTP.Types (status201)
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import Yesod.Core

data App = App
    { appPool :: ConnectionPool
    , appEnv :: Env
    , appOut :: FilePath
    -- ^ Output folder the manifest is built from.
    , appRunning :: Running
    , appWeb :: Maybe FilePath
    -- ^ Built status page (@web/dist@); the API works without it.
    }

mkYesod
    "App"
    [parseRoutes|
/api/units UnitsR GET
/api/units/#Text UnitR GET
/api/jobs JobsR GET POST
/api/jobs/#Int64 JobR GET
/api/manifest.csv ManifestR GET
/api/settings SettingsR GET
/ HomeR GET
/assets/*Texts AssetsR GET
|]

instance Yesod App where
    makeSessionBackend _ = pure Nothing

db :: (App -> ConnectionPool) -> HandlerFor App ConnectionPool
db f = f <$> getYesod

type Outputs = Map.Map Text [LatestOutput]

unitJson :: Map.Map Text NarLatest -> Outputs -> Unit -> Value
unitJson latest outs u =
    object
        [ "registry_id" .= u.registryId.text
        , "name" .= u.name
        , "prov" .= u.prov
        , "wave" .= u.wave
        , "csd_codes" .= [c.text | c <- u.csdCodes]
        , "nar" .= fmap narJson (Map.lookup u.registryId.text latest)
        , "outputs" .= object [Key.fromText o.kind .= object ["items" .= o.items, "path" .= o.path, "recorded_at" .= o.createdAt] | o <- Map.findWithDefault [] u.registryId.text outs]
        ]
  where
    narJson n =
        object
            [ "release" .= n.release
            , "addresses" .= n.addresses
            , "residential" .= n.residential
            , "buildings" .= n.locations
            , "residential_buildings" .= n.residentialLocations
            , "no_coords" .= n.noCoords
            , "recorded_at" .= n.createdAt
            ]

getUnitsR :: Handler Value
getUnitsR = do
    pool <- db appPool
    (us, latest, outs) <- liftIO (runDb pool ((,,) <$> listUnits <*> latestNar <*> latestOutputs))
    let byId = Map.fromList [(n.registryId, n) | n <- latest]
    pure (toJSON (map (unitJson byId (outputsById outs)) us))

outputsById :: [LatestOutput] -> Outputs
outputsById os = Map.fromListWith (flip (<>)) [(o.registryId, [o]) | o <- os]

getUnitR :: Text -> Handler Value
getUnitR rid = do
    pool <- db appPool
    (us, latest, box, outs) <- liftIO (runDb pool ((,,,) <$> listUnits <*> latestNar <*> unitBBox rid <*> latestOutputs))
    case [u | u <- us, u.registryId.text == rid] of
        [] -> notFound
        u : _ -> do
            let byId = Map.fromList [(n.registryId, n) | n <- latest]
            pure (object ["unit" .= unitJson byId (outputsById outs) u, "nar_bbox" .= fmap BBox.toList box])

getJobsR :: Handler Value
getJobsR = do
    app <- getYesod
    js <- liftIO (runDb app.appPool (listJobs 100))
    running <- liftIO (readTVarIO app.appRunning)
    pure (object ["jobs" .= js, "running_here" .= Map.keys running])

postJobsR :: Handler Value
postJobsR = do
    r <- requireCheckJsonBody :: Handler StepRequest
    pool <- db appPool
    now <- liftIO getCurrentTime
    i <- liftIO (runDb pool (enqueue now r))
    sendStatusJSON status201 (object ["id" .= i])

getJobR :: Int64 -> Handler Value
getJobR i = do
    pool <- db appPool
    liftIO (runDb pool (getJob i)) >>= maybe notFound (pure . toJSON)

getManifestR :: Handler TypedContent
getManifestR = do
    app <- getYesod
    us <- liftIO (runDb app.appPool listUnits)
    path <- liftIO (writeManifest app.appOut us)
    bytes <- liftIO (BS.readFile path)
    addHeader "Content-Disposition" "attachment; filename=\"manifest.csv\""
    pure (TypedContent "text/csv; charset=utf-8" (toContent bytes))

getSettingsR :: Handler Value
getSettingsR = do
    app <- getYesod
    pure (object ["out" .= app.appOut])

getHomeR :: Handler TypedContent
getHomeR = serveWeb ["index.html"] "text/html; charset=utf-8"

-- | Hashed Vite assets; path segments are checked so nothing outside the build folder is served.
getAssetsR :: [Text] -> Handler TypedContent
getAssetsR parts
    | any (\p -> T.null p || p == "." || p == ".." || T.any (`elem` ['/', '\\']) p) parts = notFound
    | otherwise = serveWeb ("assets" : parts) (mime (lastOr "" parts))
  where
    lastOr d xs = case reverse xs of
        x : _ -> x
        [] -> d
    mime f
        | ".js" `T.isSuffixOf` f = "text/javascript; charset=utf-8"
        | ".css" `T.isSuffixOf` f = "text/css; charset=utf-8"
        | ".svg" `T.isSuffixOf` f = "image/svg+xml"
        | ".map" `T.isSuffixOf` f = "application/json"
        | otherwise = "application/octet-stream"

serveWeb :: [Text] -> ContentType -> Handler TypedContent
serveWeb parts ct = do
    app <- getYesod
    case app.appWeb of
        Nothing -> notFound
        Just dir -> do
            let path = foldl (</>) dir (map T.unpack parts)
            exists <- liftIO (doesFileExist path)
            if not exists
                then notFound
                else do
                    bytes <- liftIO (BS.readFile path)
                    pure (TypedContent ct (toContent bytes))
