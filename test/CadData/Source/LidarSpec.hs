module CadData.Source.LidarSpec (spec) where

import CadData.Geo.BBox (BBox (..))
import CadData.MockServer (Hit (..), testHttp, withMock)
import CadData.Registry.Types (CsdCode (..), RegistryId (..), Unit (..))
import CadData.Source.Lidar (LidarTile (..), searchTiles, writeLidarIndex)
import Data.Aeson (Value (..), decode, encode, object, (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Lazy qualified as BL
import Data.IORef (readIORef)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8)
import Network.HTTP.Types (status200)
import Network.Wai (requestHeaderHost)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldBe)

feature :: Text -> Value
feature i =
    object
        [ "id" .= i
        , "properties" .= object ["datetime" .= ("2023-06-01T00:00:00Z" :: Text)]
        , "assets" .= object ["dtm" .= object ["href" .= ("https://x/" <> i <> "-dtm.tif")], "dsm" .= object ["href" .= ("https://x/" <> i <> "-dsm.tif")]]
        ]

spec :: Spec
spec = describe "CadData.Source.Lidar" $ do
    -- Page 1 links to page 2 by POST with a token body; page 2 links to page 3 by GET.
    let handler req body _ = case decode body :: Maybe Value of
            Just (Object o) | KM.lookup "token" o == Just (String "p2") ->
                (status200, [("Content-Type", "application/json")], encode (object ["features" .= [feature "b"], "links" .= [object ["rel" .= ("next" :: Text), "href" .= (origin req <> "/page3"), "method" .= ("GET" :: Text)]]]))
            Just _ ->
                (status200, [], encode (object ["features" .= [feature "a"], "links" .= [object ["rel" .= ("next" :: Text), "href" .= (origin req <> "/search"), "body" .= object ["token" .= ("p2" :: Text)]]]]))
            Nothing -> (status200, [], encode (object ["features" .= [feature "c"], "links" .= ([] :: [Value])]))
    it "follows POST and GET next links and collects every tile" $
        withSystemTempDirectory "lidar" $ \dir -> withMock handler $ \port hits -> do
            h <- testHttp dir
            let base = T.pack ("http://127.0.0.1:" <> show port)
            r <- searchTiles h (base <> "/search") BBox{minLon = -80, minLat = 43, maxLon = -79, maxLat = 44}
            fmap (map (.tileId)) r `shouldBe` Right ["a", "b", "c"]
            fmap (map (.dtm)) r `shouldBe` Right ["https://x/a-dtm.tif", "https://x/b-dtm.tif", "https://x/c-dtm.tif"]
            hs <- readIORef hits
            map (\x -> (x.hitMethod, x.hitPath)) hs `shouldBe` [("POST", "/search"), ("POST", "/search"), ("GET", "/page3")]
            fmap (\v -> v == object ["collections" .= ["hrdem-lidar" :: Text], "bbox" .= [-80, 43, -79, 44 :: Double], "limit" .= (200 :: Int)]) (decode (take1 hs)) `shouldBe` Just True
    it "writes the tile index and merges counts" $
        withSystemTempDirectory "lidar" $ \dir -> do
            let u rid = Unit{registryId = RegistryId{text = rid}, name = "Town", prov = "ON", wave = "Done", csdCodes = [CsdCode{text = "1"}]}
            writeLidarIndex dir (u "R001") [LidarTile{tileId = "t1", datetime = "2023", dtm = "a", dsm = "b"}]
            writeLidarIndex dir (u "R002") []
            BL.readFile (dir </> "units" </> "R001_Town" </> "lidar_tiles.csv") >>= (`shouldBe` "id,datetime,dtm,dsm\r\nt1,2023,a,b\r\n")
            decode <$> BL.readFile (dir </> "lidar_stats.json") >>= (`shouldBe` Just (object ["R001" .= (1 :: Int), "R002" .= (0 :: Int)]))
  where
    take1 hs = case hs of
        x : _ -> x.hitBody
        [] -> ""
    origin req = "http://" <> maybe "" decodeUtf8 (requestHeaderHost req)
