{- | EPSG:3347 (NAD83 / Statistics Canada Lambert) to and from geographic degrees.

StatCan's National Address Register publishes building coordinates as
@BG_X@/@BG_Y@ in this projection, not latitude/longitude. This is the
Lambert Conformal Conic with two standard parallels (EPSG method 9802) on
the GRS80 ellipsoid, written out so no PROJ binding is needed for it.
-}
module CadData.Geo.Lambert
    ( GeoPoint (..)
    , LambertPoint (..)
    , ProjectionError (..)
    , fromStatCanLambert
    , toStatCanLambert
    ) where

-- | Geographic position in decimal degrees (NAD83).
data GeoPoint = GeoPoint
    { lat :: !Double
    , lon :: !Double
    }
    deriving stock (Eq, Show)

-- | Projected position in metres (EPSG:3347).
data LambertPoint = LambertPoint
    { x :: !Double
    , y :: !Double
    }
    deriving stock (Eq, Show)

data ProjectionError
    = NonFiniteInput
    | OutsideDomain
    deriving stock (Eq, Show)

-- | Geographic degrees to EPSG:3347 metres.
toStatCanLambert :: GeoPoint -> Either ProjectionError LambertPoint
toStatCanLambert p
    | not (all finite [p.lat, p.lon]) = Left NonFiniteInput
    | abs p.lat > 90 = Left OutsideDomain
    | otherwise = Right LambertPoint{x = falseEasting + r * sin theta, y = falseNorthing + rho0 - r * cos theta}
  where
    r = semiMajor * coneF * tFn (radians p.lat) ** coneN
    theta = coneN * (radians p.lon - lon0)

-- | EPSG:3347 metres to geographic degrees (iterative latitude, converges well under 1e-9 degrees).
fromStatCanLambert :: LambertPoint -> Either ProjectionError GeoPoint
fromStatCanLambert q
    | not (all finite [q.x, q.y]) = Left NonFiniteInput
    | not (all finite [latDeg, lonDeg]) || abs latDeg > 90 = Left OutsideDomain
    | otherwise = Right GeoPoint{lat = latDeg, lon = lonDeg}
  where
    dx = q.x - falseEasting
    dy = rho0 - (q.y - falseNorthing)
    r = signum coneN * sqrt (dx * dx + dy * dy)
    tt = (r / (semiMajor * coneF)) ** (1 / coneN)
    theta = atan2 dx dy
    -- Fixed-point iteration for latitude from the isometric parameter tt.
    step phi = pi / 2 - 2 * atan (tt * ((1 - es) / (1 + es)) ** (ecc / 2))
      where
        es = ecc * sin phi
    phi8 = iterateN (8 :: Int) (pi / 2 - 2 * atan tt)
    iterateN n phi
        | n <= 0 = phi
        | otherwise = iterateN (n - 1) (step phi)
    latDeg = degrees phi8
    lonDeg = degrees (theta / coneN + lon0)

-- GRS80 ellipsoid and EPSG:3347 parameters.
semiMajor, ecc, lat0, lon0, falseEasting, falseNorthing :: Double
semiMajor = 6378137
ecc = sqrt (2 * flat - flat * flat)
  where
    flat = 1 / 298.257222101
lat0 = radians 63.390675
lon0 = radians (-91.86666666666666)
falseEasting = 6200000
falseNorthing = 3000000

-- Cone constants derived from the two standard parallels (49 N, 77 N).
coneN, coneF, rho0 :: Double
coneN = (log (mFn par1) - log (mFn par2)) / (log (tFn par1) - log (tFn par2))
coneF = mFn par1 / (coneN * tFn par1 ** coneN)
rho0 = semiMajor * coneF * tFn lat0 ** coneN

par1, par2 :: Double
par1 = radians 49
par2 = radians 77

mFn, tFn :: Double -> Double
mFn phi = cos phi / sqrt (1 - (ecc * sin phi) ^ (2 :: Int))
tFn phi = tan (pi / 4 - phi / 2) / ((1 - es) / (1 + es)) ** (ecc / 2)
  where
    es = ecc * sin phi

radians, degrees :: Double -> Double
radians = (* (pi / 180))
degrees = (* (180 / pi))

finite :: Double -> Bool
finite v = not (isNaN v || isInfinite v)
