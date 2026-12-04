{- | NRCan HRDEM LiDAR tile index per unit, from the CCMEO datacube STAC API
(collection @hrdem-lidar@), searched with each unit's NAR bounding box.

Writes @<out>/units/<id>_<name>/lidar_tiles.csv@ (@id, datetime, dtm, dsm@, as
the prototype) and merges tile counts into @<out>/lidar_stats.json@. A unit
with zero tiles has no LiDAR coverage and is flagged for satellite blocks.
-}
module CadData.Source.Lidar
    ( LidarTile (..)
    , parsePage
    , readNarBoxes
    , searchTiles
    , stacSearchUrl
    , writeLidarIndex
    ) where

import CadData.Geo.BBox (BBox (..))
import CadData.Geo.BBox qualified as BBox
import CadData.Http (Http, HttpError (..), getJson, postJson)
import CadData.Registry.Parse (unitDirName)
import CadData.Registry.Types (RegistryId (..), Unit (..))
import CadData.Source.Nar.Row (csvLine)
import Data.Aeson (Value (..), eitherDecodeStrict', encode, object, toJSON, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString qualified as BS
import Data.ByteString.Builder (toLazyByteString)
import Data.ByteString.Lazy qualified as BL
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))

stacSearchUrl :: Text
stacSearchUrl = "https://datacube.services.geo.ca/stac/api/search"

data LidarTile = LidarTile
    { tileId :: !Text
    , datetime :: !Text
    , dtm :: !Text
    , dsm :: !Text
    }
    deriving stock (Eq, Show)

-- | How to fetch the next page, from a STAC @next@ link.
data Next
    = NextGet Text
    | NextPost Text (Maybe Value)

-- | Tiles of one STAC response page, and its next link if any.
parsePage :: Value -> ([LidarTile], Maybe (Text, Maybe Text, Maybe Value))
parsePage v = (tiles, next)
  where
    obj = case v of
        Object o -> o
        _ -> KM.empty
    arr k o = case KM.lookup k o of
        Just (Array a) -> toList a
        _ -> []
    str k o = case KM.lookup k o of
        Just (String s) -> Just s
        _ -> Nothing
    sub k o = case KM.lookup k o of
        Just (Object s) -> s
        _ -> KM.empty
    tiles = mapMaybe tile (arr "features" obj)
    tile f = case f of
        Object o -> do
            i <- str "id" o
            let assets = sub "assets" o
                href k = fromMaybe "" (str "href" (sub k assets))
            pure LidarTile{tileId = i, datetime = fromMaybe "" (str "datetime" (sub "properties" o)), dtm = href "dtm", dsm = href "dsm"}
        _ -> Nothing
    next = case [o | Object o <- arr "links" obj, str "rel" o == Just "next"] of
        o : _ -> (\h -> (h, str "method" o, KM.lookup "body" o)) <$> str "href" o
        [] -> Nothing

{- | Every tile intersecting the box, following @next@ links (POST with the
link's body, or GET when the link says so), at most 200 pages.
-}
searchTiles :: Http -> Text -> BBox -> IO (Either HttpError [LidarTile])
searchTiles h url box = go (200 :: Int) [] (NextPost url (Just body0))
  where
    body0 = object ["collections" .= ["hrdem-lidar" :: Text], "bbox" .= BBox.toList box, "limit" .= (200 :: Int)]
    go 0 acc _ = pure (Right (concat (reverse acc)))
    go n acc step = do
        r <- case step of
            NextGet u -> getJson h u
            NextPost u b -> postJson h u (fromMaybe body0 b)
        case r of
            Left e -> pure (Left e)
            Right v -> case parsePage v of
                (ts, Nothing) -> pure (Right (concat (reverse (ts : acc))))
                (ts, Just (href, m, b))
                    | m == Just "GET" -> go (n - 1) (ts : acc) (NextGet href)
                    | otherwise -> go (n - 1) (ts : acc) (NextPost href b)

-- | Unit bounding boxes from @<out>/nar_stats.json@ (written by the NAR step), keyed by registry ID.
readNarBoxes :: FilePath -> IO (Either Text (Map Text BBox))
readNarBoxes out = do
    let p = out </> "nar_stats.json"
    exists <- doesFileExist p
    if not exists
        then pure (Left (T.pack p <> " not found: run `cad-cli nar` first"))
        else do
            raw <- BS.readFile p
            pure $ case eitherDecodeStrict' raw of
                Right (Object o) | Just (Object b) <- KM.lookup "bbox" o -> Right (Map.fromList [(Key.toText k, box) | (k, v) <- KM.toList b, Just box <- [toBox v]])
                _ -> Left (T.pack p <> ": no bbox object")
  where
    toBox v = case v of
        Array a -> case [d | Number d <- toList a] of
            [a1, b1, c1, d1] -> Just BBox{minLon = realToFrac a1, minLat = realToFrac b1, maxLon = realToFrac c1, maxLat = realToFrac d1}
            _ -> Nothing
        _ -> Nothing

-- | Write a unit's tile index and merge its count into @lidar_stats.json@.
writeLidarIndex :: FilePath -> Unit -> [LidarTile] -> IO ()
writeLidarIndex out u tiles = do
    let dir = out </> "units" </> unitDirName u
    createDirectoryIfMissing True dir
    BL.writeFile (dir </> "lidar_tiles.csv") . toLazyByteString $
        csvLine ["id", "datetime", "dtm", "dsm"] <> foldMap (\t -> csvLine (map encodeUtf8 [t.tileId, t.datetime, t.dtm, t.dsm])) tiles
    let statsPath = out </> "lidar_stats.json"
    exists <- doesFileExist statsPath
    prev <-
        if exists
            then either (const KM.empty) asObject . eitherDecodeStrict' <$> BS.readFile statsPath
            else pure KM.empty
    BL.writeFile statsPath (encode (Object (KM.insert (Key.fromText u.registryId.text) (toJSON (length tiles)) prev)))
  where
    asObject v = case v of
        Object o -> o
        _ -> KM.empty
