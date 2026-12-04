{- | Finding and downloading the newest NAR release.

StatCan publishes each release as @<base><YYYYMM>.zip@. Candidates are the
last months, newest first; the first that answers 200 to a HEAD request wins.
-}
module CadData.Source.Nar.Release
    ( FetchedRelease (..)
    , candidateReleases
    , fetchLatestNar
    , findLatestRelease
    , narBaseUrl
    ) where

import CadData.Http (CachedFile (..), Http, HttpError (..), download, headStatus)
import Control.Exception (IOException, try)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (Day, addGregorianMonthsClip, toGregorian)
import System.Directory (createDirectoryIfMissing, createFileLink, doesPathExist, makeAbsolute, removeFile)
import System.FilePath ((</>))
import Text.Printf (printf)

narBaseUrl :: Text
narBaseUrl = "https://www150.statcan.gc.ca/n1/pub/46-26-0002/2022001/"

-- | @YYYYMM@ for the given day's month and the months before it, newest first.
candidateReleases :: Day -> Int -> [Text]
candidateReleases today n = [ym (addGregorianMonthsClip (negate (fromIntegral k)) today) | k <- [0 .. n - 1]]
  where
    ym d = let (y, m, _) = toGregorian d in T.pack (printf "%04d%02d" y m)

-- | Newest candidate that exists. 404 (and other 4xx) moves on; transport errors stop the search.
findLatestRelease :: Http -> Text -> [Text] -> IO (Either HttpError (Maybe Text))
findLatestRelease h base = go
  where
    go [] = pure (Right Nothing)
    go (rel : rest) = do
        r <- headStatus h (base <> rel <> ".zip")
        case r of
            Left e -> pure (Left e)
            Right 200 -> pure (Right (Just rel))
            Right _ -> go rest

data FetchedRelease = FetchedRelease
    { release :: !Text
    -- ^ For example @NAR_202606@.
    , zipLink :: !FilePath
    -- ^ @<out>/raw/NAR_<YYYYMM>.zip@, a link to the cached blob.
    , blob :: !CachedFile
    }
    deriving stock (Eq, Show)

{- | Download the newest release (cached by content) and link it as
@<out>/raw/NAR_<YYYYMM>.zip@, the name the loader takes the release from.
-}
fetchLatestNar :: Http -> Text -> [Text] -> FilePath -> IO (Either HttpError FetchedRelease)
fetchLatestNar h base candidates out = do
    found <- findLatestRelease h base candidates
    case found of
        Left e -> pure (Left e)
        Right Nothing -> pure (Left (HttpStatus (base <> "{" <> T.intercalate "," candidates <> "}.zip") 404))
        Right (Just rel) -> do
            got <- download h (base <> rel <> ".zip")
            case got of
                Left e -> pure (Left e)
                Right f -> do
                    let link = out </> "raw" </> ("NAR_" <> T.unpack rel <> ".zip")
                    r <- try $ do
                        createDirectoryIfMissing True (out </> "raw")
                        exists <- doesPathExist link
                        if exists then removeFile link else pure ()
                        target <- makeAbsolute f.path
                        createFileLink target link
                    pure $ case r of
                        Left (e :: IOException) -> Left (HttpIo (T.pack (show e)))
                        Right () -> Right FetchedRelease{release = "NAR_" <> rel, zipLink = link, blob = f}
