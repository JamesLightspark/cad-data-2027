module CadData.ServerSpec (spec) where

import CadData.Commands (Env (..))
import CadData.Db (runDb)
import CadData.Db.Nar (recordNarRun)
import CadData.Db.Registry (importUnits)
import CadData.Geo.BBox (BBox (..))
import CadData.Jobs (newRunning)
import CadData.Registry.Types (CsdCode (..), RegistryId (..), Unit (..))
import CadData.Server (App (..))
import CadData.Source.Nar.Types (NarSummary (..), UnitStats (..))
import CadData.TestDb (dbIt)
import Data.Aeson (Value (..), decode, object, toJSON, (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Lazy qualified as BL
import Data.Foldable (toList)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian)
import Network.HTTP.Client (Request (..), RequestBody (..), Response (..), defaultManagerSettings, httpLbs, managerSetProxy, newManager, noProxy, parseRequest)
import Network.HTTP.Types (statusCode)
import Network.Wai.Handler.Warp (testWithApplication)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, shouldBe)
import Yesod.Core (toWaiApp)

unit :: Text -> Text -> Unit
unit rid nm = Unit{registryId = RegistryId{text = rid}, name = nm, prov = "ON", wave = "Done", csdCodes = [CsdCode{text = "3520005"}]}

spec :: Spec
spec = describe "CadData.Server (PostgreSQL)" $
    dbIt "serves units, jobs and the manifest" $ \pool -> withSystemTempDirectory "srv" $ \dir -> do
        -- Whole seconds: PostgreSQL keeps microseconds, so finer times would not round-trip.
        let now = UTCTime (fromGregorian 2026 12 3) 3600
            us = [unit "R001" "Alpha", unit "R002" "Beta"]
            stats = UnitStats{addresses = 10, residential = 8, noCoords = 0, locations = 6, residentialLocations = 5}
            summary =
                NarSummary
                    { release = "NAR_202606"
                    , perUnit = Map.fromList [(RegistryId{text = "R001"}, stats)]
                    , perUnitBox = Map.fromList [(RegistryId{text = "R001"}, BBox{minLon = -79.6, minLat = 43.5, maxLon = -79.1, maxLat = 43.9})]
                    , locationsKept = 6
                    , addressRowsRead = 10
                    }
        _ <- runDb pool (importUnits now us)
        _ <- runDb pool (recordNarRun now now dir us summary)
        running <- newRunning
        let env = Env{registryPath = "config/units.csv", cacheDir = dir, pool = Just pool, logLine = const (pure ())}
        app <- toWaiApp App{appPool = pool, appEnv = env, appOut = dir, appRunning = running, appWeb = Nothing}
        mgr <- newManager (managerSetProxy noProxy defaultManagerSettings)
        testWithApplication (pure app) $ \port -> do
            let call m path body = do
                    req <- parseRequest ("http://127.0.0.1:" <> show port <> path)
                    resp <- httpLbs req{method = m, requestBody = RequestBodyLBS body, requestHeaders = [("Content-Type", "application/json"), ("Accept", "application/json")]} mgr
                    pure (statusCode (responseStatus resp), responseBody resp)
            (s1, b1) <- call "GET" "/api/units" ""
            s1 `shouldBe` 200
            case decode b1 of
                Just (Array a) -> do
                    length a `shouldBe` 2
                    [KM.lookup "nar" o | Object o <- toList a] `shouldBe` [Just (object ["release" .= ("NAR_202606" :: Text), "addresses" .= (10 :: Int), "residential" .= (8 :: Int), "buildings" .= (6 :: Int), "residential_buildings" .= (5 :: Int), "no_coords" .= (0 :: Int), "recorded_at" .= now]), Just Null]
                other -> fail (show other)
            (s2, b2) <- call "GET" "/api/units/R001" ""
            (s2, fmap (KM.lookup "nar_bbox") (decodeObj b2)) `shouldBe` (200, Just (Just (toJSONList [-79.6, 43.5, -79.1, 43.9])))
            fst <$> call "GET" "/api/units/R999" "" >>= (`shouldBe` 404)
            (s3, b3) <- call "POST" "/api/jobs" "{\"step\":\"manifest\",\"out\":\"x\"}"
            s3 `shouldBe` 201
            case decodeObj b3 >>= KM.lookup "id" of
                Just (Number n) -> do
                    (s4, b4) <- call "GET" ("/api/jobs/" <> show (truncate n :: Int)) ""
                    (s4, decodeObj b4 >>= KM.lookup "status") `shouldBe` (200, Just (String "queued"))
                other -> fail (show other)
            fst <$> call "POST" "/api/jobs" "{\"step\":\"bogus\",\"out\":\"x\"}" >>= (`shouldBe` 400)
            (s5, b5) <- call "GET" "/api/manifest.csv" ""
            (s5, BL.take 12 b5) `shouldBe` (200, "Registry ID,")
            (s6, b6) <- call "GET" "/api/settings" ""
            (s6, decodeObj b6 >>= KM.lookup "out") `shouldBe` (200, Just (toJSON dir))
            -- No built page configured: the API still works, / is 404, and paths cannot escape.
            fst <$> call "GET" "/" "" >>= (`shouldBe` 404)
            fst <$> call "GET" "/assets/..%2F..%2Fetc%2Fpasswd" "" >>= (`shouldBe` 404)
  where
    decodeObj b = case decode b of
        Just (Object o) -> Just o
        _ -> Nothing
    toJSONList :: [Double] -> Value
    toJSONList = toJSON
