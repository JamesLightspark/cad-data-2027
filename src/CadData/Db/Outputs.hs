-- | Generic run and per-unit output records (sources other than NAR, which has its own stats table).
module CadData.Db.Outputs
    ( OutputRow (..)
    , recordOutputs
    ) where

import CadData.Db.Models qualified as M
import CadData.Registry.Types (RegistryId (..), Unit (..))
import Control.Monad (forM, forM_)
import Data.Text (Text)
import Data.Time (UTCTime)
import Database.Persist (Entity (..), getBy, insert, insert_)

data OutputRow = OutputRow
    { unit :: !Unit
    , kind :: !Text
    , path :: !Text
    , items :: !Int
    }

{- | Record a run of @command@ against a source release, with one output per row.
Units must already be imported; otherwise nothing is written and the missing IDs are returned.
-}
recordOutputs :: UTCTime -> UTCTime -> Text -> Text -> Text -> [OutputRow] -> M.SqlPersistT' (Either [Text] M.RunId)
recordOutputs started finished cmd srcCode rel rows = do
    keyed <- forM rows $ \r -> (,) r . fmap entityKey <$> getBy (M.UniqueRegistryId r.unit.registryId.text)
    case [r.unit.registryId.text | (r, Nothing) <- keyed] of
        missing@(_ : _) -> pure (Left missing)
        [] -> do
            src <- getBy (M.UniqueSourceRelease srcCode rel)
            srcKey <- maybe (insert M.Source{M.sourceCode = srcCode, M.sourceRelease = rel, M.sourceFirstSeenAt = finished}) (pure . entityKey) src
            run <- insert M.Run{M.runCommand = cmd, M.runStartedAt = started, M.runFinishedAt = Just finished, M.runStatus = "done", M.runDetail = Nothing}
            forM_ keyed $ \(r, mk) -> forM_ mk $ \k ->
                insert_
                    M.UnitOutput
                        { M.unitOutputUnit = k
                        , M.unitOutputSource = srcKey
                        , M.unitOutputRun = run
                        , M.unitOutputKind = r.kind
                        , M.unitOutputPath = r.path
                        , M.unitOutputItems = r.items
                        , M.unitOutputCreatedAt = finished
                        }
            pure (Right run)
