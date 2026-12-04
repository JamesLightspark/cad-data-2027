{- | Safe GDAL/OGR vector reading over the C shim: open a dataset (any GDAL
path, including @/vsizip/@), filter its first layer with an OGR SQL @WHERE@
clause, and fold over its features. Geometries come back as GeoJSON in
EPSG:4326, longitude first; attributes as text. Every failure is a 'GdalError'
value and the dataset is always closed.
-}
module CadData.Gdal
    ( GdalError (..)
    , VectorFeature (..)
    , foldVector
    ) where

import CadData.Gdal.FFI (CadVec, c_cad_free, c_cad_vec_close, c_cad_vec_field_count, c_cad_vec_field_name, c_cad_vec_next, c_cad_vec_open)
import Control.Exception (bracket)
import Control.Monad (forM)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)
import Foreign.C.String (CString, peekCString, withCString)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)

newtype GdalError = GdalError {message :: Text}
    deriving stock (Eq, Show)

data VectorFeature = VectorFeature
    { geometry :: !(Maybe ByteString)
    -- ^ GeoJSON geometry, EPSG:4326 (longitude, latitude).
    , fields :: ![(Text, Maybe Text)]
    -- ^ Attributes in layer order; 'Nothing' for null.
    }
    deriving stock (Eq, Show)

errLen :: Int
errLen = 1024

{- | Fold over the features of the dataset's first layer that match the filter
(empty filter: all). The step may stop early by returning 'Left'.
-}
foldVector :: forall acc. FilePath -> Text -> acc -> (acc -> VectorFeature -> IO (Either Text acc)) -> IO (Either GdalError acc)
foldVector path whereClause acc0 step =
    allocaBytes errLen $ \err ->
        withCString path $ \cPath ->
            withCString (T.unpack whereClause) $ \cWhere ->
                bracket (c_cad_vec_open cPath cWhere err (fromIntegral errLen)) closeIf $ \h ->
                    if h == nullPtr
                        then Left . GdalError . T.pack <$> peekCString err
                        else do
                            n <- fromIntegral <$> c_cad_vec_field_count h
                            names <- forM [0 .. n - 1] $ \i -> c_cad_vec_field_name h (fromIntegral i) >>= fmap T.pack . peekCString
                            loop h err n names acc0
  where
    closeIf h = if h == nullPtr then pure () else c_cad_vec_close h
    loop :: Ptr CadVec -> CString -> Int -> [Text] -> acc -> IO (Either GdalError acc)
    loop h err n names acc = do
        r <- nextOne h err n
        case r of
            Left e -> pure (Left e)
            Right Nothing -> pure (Right acc)
            Right (Just (geom, vals)) -> do
                s <- step acc VectorFeature{geometry = geom, fields = zip names vals}
                case s of
                    Left e -> pure (Left (GdalError e))
                    Right acc' -> acc' `seq` loop h err n names acc'

nextOne :: Ptr CadVec -> CString -> Int -> IO (Either GdalError (Maybe (Maybe ByteString, [Maybe Text])))
nextOne h err n =
    with nullPtr $ \geomOut ->
        allocaArray (max 1 n) $ \fieldsOut -> do
            rc <- c_cad_vec_next h geomOut fieldsOut err (fromIntegral errLen)
            case rc of
                1 -> do
                    g <- peek geomOut >>= takeString
                    ptrs <- peekArray n fieldsOut
                    vals <- mapM (fmap (fmap (decodeUtf8With lenientDecode)) . takeString) ptrs
                    pure (Right (Just (g, vals)))
                0 -> pure (Right Nothing)
                _ -> Left . GdalError . T.pack <$> peekCString err
  where
    -- Copy a C string into Haskell memory and free it.
    takeString :: CString -> IO (Maybe ByteString)
    takeString p
        | p == nullPtr = pure Nothing
        | otherwise = do
            b <- BS.packCString p
            c_cad_free p
            pure (Just b)
