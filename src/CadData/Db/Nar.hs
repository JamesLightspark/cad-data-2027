-- | Recording a NAR run in the database: source release, run, and per-unit outputs with stats.
module CadData.Db.Nar
    ( recordNarRun
    ) where

import CadData.Db.Models qualified as M
import CadData.Geo.BBox (BBox (..))
import CadData.Registry.Parse (unitDirName)
import CadData.Registry.Types (RegistryId (..), Unit (..))
import CadData.Source.Nar.Types (NarSummary (..), UnitStats (..))
import Control.Monad (forM, forM_)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Database.Persist (Entity (..), getBy, insert, insert_)
import System.FilePath ((</>))

{- | Record a finished NAR run. Every unit with stats must already be in the
database (@cad-cli registry import@); otherwise nothing is written and the
missing registry IDs are returned.
-}
recordNarRun :: UTCTime -> UTCTime -> FilePath -> [Unit] -> NarSummary -> M.SqlPersistT' (Either [Text] M.RunId)
recordNarRun started finished outDir us summary = do
    let wanted = [(u, s) | u <- us, Just s <- [Map.lookup u.registryId summary.perUnit]]
    keyed <- forM wanted $ \(u, s) -> do
        e <- getBy (M.UniqueRegistryId u.registryId.text)
        pure (u, s, entityKey <$> e)
    let missing = [u.registryId.text | (u, _, Nothing) <- keyed]
    if not (null missing)
        then pure (Left missing)
        else do
            src <- getBy (M.UniqueSourceRelease "nar" summary.release)
            srcKey <- case src of
                Just (Entity k _) -> pure k
                Nothing -> insert M.Source{M.sourceCode = "nar", M.sourceRelease = summary.release, M.sourceFirstSeenAt = finished}
            run <-
                insert
                    M.Run
                        { M.runCommand = "nar"
                        , M.runStartedAt = started
                        , M.runFinishedAt = Just finished
                        , M.runStatus = "done"
                        , M.runDetail = Just (T.pack (show (Map.size summary.perUnit)) <> " units, release " <> summary.release)
                        }
            forM_ keyed $ \(u, s, mk) -> forM_ mk $ \k -> do
                out <-
                    insert
                        M.UnitOutput
                            { M.unitOutputUnit = k
                            , M.unitOutputSource = srcKey
                            , M.unitOutputRun = run
                            , M.unitOutputKind = "addresses_nar"
                            , M.unitOutputPath = T.pack (outDir </> "units" </> unitDirName u </> "addresses_nar.csv")
                            , M.unitOutputItems = s.addresses
                            , M.unitOutputCreatedAt = finished
                            }
                let box = Map.lookup u.registryId summary.perUnitBox
                insert_
                    M.NarUnitStats
                        { M.narUnitStatsOutput = out
                        , M.narUnitStatsResidential = s.residential
                        , M.narUnitStatsNoCoords = s.noCoords
                        , M.narUnitStatsLocations = s.locations
                        , M.narUnitStatsResidentialLocations = s.residentialLocations
                        , M.narUnitStatsMinLon = (.minLon) <$> box
                        , M.narUnitStatsMinLat = (.minLat) <$> box
                        , M.narUnitStatsMaxLon = (.maxLon) <$> box
                        , M.narUnitStatsMaxLat = (.maxLat) <$> box
                        }
            pure (Right run)
