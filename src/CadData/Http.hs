{- | One HTTP client for every network source: a shared TLS manager (proxy from
the environment), retries with exponential backoff on transient failures, JSON
helpers, and resumable downloads into a content-addressed cache.

Cache layout under the cache directory:

* @blobs/<sha256>@: finished downloads, named by content hash.
* @urls/<sha256 of url>@: one line, @<content sha256> <size>@; a hit means no network.
* @partial/<sha256 of url>.part@: an interrupted download, resumed with a @Range@ request.
-}
module CadData.Http
    ( CachedFile (..)
    , Http (..)
    , HttpError (..)
    , download
    , getJson
    , headStatus
    , newHttp
    , postJson
    , withRetries
    ) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, try)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.Aeson (Value, eitherDecode, encode)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as B16
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8With, encodeUtf8)
import Data.Text.Encoding.Error (lenientDecode)
import Network.HTTP.Client
    ( BodyReader
    , HttpException (..)
    , Manager
    , Request (..)
    , RequestBody (RequestBodyLBS)
    , Response (..)
    , brRead
    , httpLbs
    , parseRequest
    , withResponse
    )
import Network.HTTP.Client.TLS (newTlsManager)
import Network.HTTP.Types (hAccept, hContentType, hRange, hUserAgent, statusCode)
import System.Directory (createDirectoryIfMissing, doesFileExist, getFileSize, removeFile, renameFile)
import System.FilePath ((</>))
import System.IO (IOMode (AppendMode, WriteMode), withBinaryFile)

data Http = Http
    { manager :: !Manager
    , cacheDir :: !FilePath
    , retries :: !Int
    -- ^ Extra attempts after the first, for transient failures only.
    , baseDelayMs :: !Int
    -- ^ First backoff delay; doubles on each retry.
    , userAgent :: !ByteString
    }

data HttpError
    = -- | URL and status code (not retried when 4xx other than 408 and 429).
      HttpStatus Text Int
    | -- | URL and connection or protocol failure.
      HttpTransport Text Text
    | -- | URL and JSON decoding error.
      HttpBadJson Text Text
    | -- | Local file failure.
      HttpIo Text
    | -- | Unparseable URL.
      HttpBadUrl Text
    deriving stock (Eq, Show)

data CachedFile = CachedFile
    { path :: !FilePath
    -- ^ The blob, @<cache>/blobs/<sha256>@.
    , sha256 :: !Text
    , size :: !Integer
    , fromCache :: !Bool
    -- ^ True when no network request was made.
    }
    deriving stock (Eq, Show)

newHttp :: FilePath -> IO Http
newHttp dir = do
    m <- newTlsManager
    pure Http{manager = m, cacheDir = dir, retries = 4, baseDelayMs = 1000, userAgent = "Lightspark-HomeIQ-cad-data/0.1"}

transient :: HttpError -> Bool
transient e = case e of
    HttpStatus _ c -> c == 408 || c == 429 || c >= 500
    HttpTransport _ _ -> True
    _ -> False

-- | Run the action again on transient errors, waiting base, 2*base, 4*base ... milliseconds.
withRetries :: Http -> IO (Either HttpError a) -> IO (Either HttpError a)
withRetries h act = go 0
  where
    go n = do
        r <- act
        case r of
            Left e | transient e && n < h.retries -> threadDelay (h.baseDelayMs * 1000 * 2 ^ n) >> go (n + 1)
            _ -> pure r

request :: Http -> Text -> IO (Either HttpError Request)
request h url = do
    r <- try (parseRequest (T.unpack url))
    pure $ case r of
        Left (e :: HttpException) -> Left (HttpBadUrl (url <> ": " <> T.pack (show e)))
        Right q -> Right q{requestHeaders = (hUserAgent, h.userAgent) : requestHeaders q}

-- | Run a request; the response must be 2xx. HTTP exceptions become 'HttpTransport'.
send :: Http -> Text -> (Request -> Request) -> IO (Either HttpError BL.ByteString)
send h url modify = withRetries h $ do
    q <- request h url
    case q of
        Left e -> pure (Left e)
        Right req -> do
            r <- try (httpLbs (modify req) h.manager)
            pure $ case r of
                Left (e :: HttpException) -> Left (HttpTransport url (describe e))
                Right resp
                    | ok (code resp) -> Right (responseBody resp)
                    | otherwise -> Left (HttpStatus url (code resp))
  where
    code = statusCode . responseStatus
    ok c = c >= 200 && c < 300

-- | Status code of a HEAD request (any status, including 404, is a 'Right').
headStatus :: Http -> Text -> IO (Either HttpError Int)
headStatus h url = withRetries h $ do
    q <- request h url
    case q of
        Left e -> pure (Left e)
        Right req -> do
            r <- try (httpLbs req{method = "HEAD"} h.manager)
            pure $ case r of
                Left (e :: HttpException) -> Left (HttpTransport url (describe e))
                Right resp ->
                    let c = statusCode (responseStatus resp)
                     in if c >= 500 || c == 429 || c == 408 then Left (HttpStatus url c) else Right c

getJson :: Http -> Text -> IO (Either HttpError Value)
getJson h url = (>>= decodeJson url) <$> send h url (\r -> r{requestHeaders = (hAccept, "application/json") : requestHeaders r})

postJson :: Http -> Text -> Value -> IO (Either HttpError Value)
postJson h url body = (>>= decodeJson url) <$> send h url setBody
  where
    setBody r =
        r
            { method = "POST"
            , requestBody = RequestBodyLBS (encode body)
            , requestHeaders = (hContentType, "application/json") : (hAccept, "application/json") : requestHeaders r
            }

decodeJson :: Text -> BL.ByteString -> Either HttpError Value
decodeJson url b = either (Left . HttpBadJson url . T.pack) Right (eitherDecode b)

{- | Download a URL into the cache, or return the cached blob without any
request. An interrupted download resumes from its partial file with a
@Range@ request (a server that ignores the range sends everything again).
-}
download :: Http -> Text -> IO (Either HttpError CachedFile)
download h url = do
    let key = hexHash (encodeUtf8 url)
        urlsDir = h.cacheDir </> "urls"
        blobsDir = h.cacheDir </> "blobs"
        partDir = h.cacheDir </> "partial"
        indexFile = urlsDir </> T.unpack key
        partFile = partDir </> T.unpack key <> ".part"
    prepared <- ioTry (mapM_ (createDirectoryIfMissing True) [urlsDir, blobsDir, partDir])
    case prepared of
        Left e -> pure (Left e)
        Right () -> do
            hit <- cached indexFile blobsDir
            case hit of
                Just f -> pure (Right f)
                Nothing -> do
                    fetched <- withRetries h (fetchTo partFile)
                    case fetched of
                        Left e -> pure (Left e)
                        Right () -> ioTry $ do
                            digest <- hexHash' <$> BL.readFile partFile
                            sz <- getFileSize partFile
                            let blob = blobsDir </> T.unpack digest
                            renameFile partFile blob
                            BS.writeFile indexFile (encodeUtf8 (digest <> " " <> T.pack (show sz) <> "\n"))
                            pure CachedFile{path = blob, sha256 = digest, size = sz, fromCache = False}
  where
    fetchTo partFile = do
        have <- doesFileExist partFile
        offset <- if have then getFileSize partFile else pure 0
        q <- request h url
        case q of
            Left e -> pure (Left e)
            Right req0 -> do
                let req = if offset > 0 then req0{requestHeaders = (hRange, BC.pack ("bytes=" <> show offset <> "-")) : requestHeaders req0} else req0
                r <- try $ withResponse req h.manager $ \resp -> do
                    let c = statusCode (responseStatus resp)
                    case c of
                        206 | offset > 0 -> Right <$> sink AppendMode partFile (responseBody resp)
                        200 -> Right <$> sink WriteMode partFile (responseBody resp)
                        416 | offset > 0 -> pure (Right ()) -- partial file is already complete
                        _ -> pure (Left (HttpStatus url c))
                pure $ case r of
                    Left (e :: HttpException) -> Left (HttpTransport url (describe e))
                    Right v -> v
    sink :: IOMode -> FilePath -> BodyReader -> IO ()
    sink mode file body = withBinaryFile file mode $ \hdl ->
        let loop = do
                chunk <- brRead body
                if BS.null chunk then pure () else BS.hPut hdl chunk >> loop
         in loop

cached :: FilePath -> FilePath -> IO (Maybe CachedFile)
cached indexFile blobsDir = do
    has <- doesFileExist indexFile
    if not has
        then pure Nothing
        else do
            line <- decodeUtf8With lenientDecode <$> BS.readFile indexFile
            case T.words line of
                [digest, sz] | [(n, "")] <- reads (T.unpack sz) -> do
                    let blob = blobsDir </> T.unpack digest
                    present <- doesFileExist blob
                    actual <- if present then getFileSize blob else pure (-1)
                    if actual == n
                        then pure (Just CachedFile{path = blob, sha256 = digest, size = n, fromCache = True})
                        else removeFile indexFile >> pure Nothing
                _ -> pure Nothing

hexHash :: ByteString -> Text
hexHash = decodeUtf8With lenientDecode . B16.encode . SHA256.hash

hexHash' :: BL.ByteString -> Text
hexHash' = decodeUtf8With lenientDecode . B16.encode . SHA256.hashlazy

-- | The cause only, without the request dump.
describe :: HttpException -> Text
describe e = case e of
    HttpExceptionRequest _ c -> T.pack (show c)
    InvalidUrlException u why -> T.pack (u <> ": " <> why)

ioTry :: IO a -> IO (Either HttpError a)
ioTry act = do
    r <- try act
    pure $ case r of
        Left (e :: IOException) -> Left (HttpIo (T.pack (show e)))
        Right a -> Right a
