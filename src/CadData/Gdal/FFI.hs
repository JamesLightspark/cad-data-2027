{-# LANGUAGE CApiFFI #-}

-- | Raw bindings to @cbits/cad_gdal.c@. Use "CadData.Gdal" instead.
module CadData.Gdal.FFI
    ( CadVec
    , c_cad_free
    , c_cad_vec_close
    , c_cad_vec_field_count
    , c_cad_vec_field_name
    , c_cad_vec_next
    , c_cad_vec_open
    ) where

import Foreign.C.String (CString)
import Foreign.C.Types (CInt (..))
import Foreign.Ptr (Ptr)

-- | Opaque reader handle.
data CadVec

foreign import capi safe "cad_gdal.h cad_vec_open"
    c_cad_vec_open :: CString -> CString -> CString -> CInt -> IO (Ptr CadVec)

foreign import capi unsafe "cad_gdal.h cad_vec_field_count"
    c_cad_vec_field_count :: Ptr CadVec -> IO CInt

foreign import capi unsafe "cad_gdal.h cad_vec_field_name"
    c_cad_vec_field_name :: Ptr CadVec -> CInt -> IO CString

foreign import capi safe "cad_gdal.h cad_vec_next"
    c_cad_vec_next :: Ptr CadVec -> Ptr CString -> Ptr CString -> CString -> CInt -> IO CInt

foreign import capi safe "cad_gdal.h cad_vec_close"
    c_cad_vec_close :: Ptr CadVec -> IO ()

foreign import capi unsafe "cad_gdal.h cad_free"
    c_cad_free :: CString -> IO ()
