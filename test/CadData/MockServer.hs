-- | In-process HTTP server for network tests, with a request log.
module CadData.MockServer
    ( Hit (..)
    , testHttp
    , withMock
    ) where

import CadData.Http (Http (..))
import Data.ByteString (ByteString)
import Data.CaseInsensitive qualified as CI
import Data.ByteString.Lazy qualified as BL
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Network.HTTP.Client (managerSetProxy, newManager, noProxy)
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types (Status)
import Network.Wai (Request, rawPathInfo, requestHeaders, requestMethod, responseLBS, strictRequestBody)
import Network.Wai.Handler.Warp (testWithApplication)

data Hit = Hit
    { hitMethod :: ByteString
    , hitPath :: ByteString
    , hitRange :: Maybe ByteString
    , hitBody :: BL.ByteString
    }

{- | Serve the handler on a free local port. The handler sees the request, its
body and how many earlier requests hit the same path.
-}
withMock :: (Request -> BL.ByteString -> Int -> (Status, [(ByteString, ByteString)], BL.ByteString)) -> (Int -> IORef [Hit] -> IO a) -> IO a
withMock handler act = do
    hits <- newIORef []
    let app req respond = do
            body <- strictRequestBody req
            seen <- length . filter (\x -> x.hitPath == rawPathInfo req) <$> readIORef hits
            atomicModifyIORef' hits (\hs -> (hs <> [Hit{hitMethod = requestMethod req, hitPath = rawPathInfo req, hitRange = lookup "Range" (requestHeaders req), hitBody = body}], ()))
            let (st, hdrs, out) = handler req body seen
            respond (responseLBS st [(CI.mk k, v) | (k, v) <- hdrs] out)
    testWithApplication (pure app) (`act` hits)

-- | Client for tests: no proxy, 1 ms backoff.
testHttp :: FilePath -> IO Http
testHttp dir = do
    m <- newManager (managerSetProxy noProxy tlsManagerSettings)
    pure Http{manager = m, cacheDir = dir, retries = 3, baseDelayMs = 1, userAgent = "test"}
