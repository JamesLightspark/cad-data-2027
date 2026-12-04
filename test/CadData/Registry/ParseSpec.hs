module CadData.Registry.ParseSpec (spec) where

import CadData.Registry.Parse (csdToUnit, parseRegistry, readRegistryFile, selectUnits, unitDirName)
import CadData.Registry.Types (CsdCode (..), RegistryError (..), RegistryId (..), Unit (..))
import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Hedgehog (forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

sample :: Text
sample =
    T.concat
        [ "\xFEFFregistry_id,unit,prov,wave,csd_codes\r\n"
        , "R001,Calgary,AB,Done,4806016\r\n"
        , "R328,\"Kenora, Unorganized\",on,4. New,3560090\r\n"
        , "R400,Two Parts,BC,4. New, 5915022 ;5915025;\r\n"
        , "\r\n"
        ]

mkUnit :: Text -> [Text] -> Unit
mkUnit rid cs = Unit{registryId = RegistryId{text = rid}, name = rid, prov = "ON", wave = "Done", csdCodes = [CsdCode{text = c} | c <- cs]}

spec :: Spec
spec = describe "CadData.Registry.Parse" $ do
    describe "parseRegistry" $ do
        it "reads quoted names, CRLF, a BOM and semicolon CSD lists" $
            case parseRegistry "sample" sample of
                Left err -> expectationFailure (show err)
                Right us -> do
                    map (.registryId.text) us `shouldBe` ["R001", "R328", "R400"]
                    map (.name) us `shouldBe` ["Calgary", "Kenora, Unorganized", "Two Parts"]
                    map (.prov) us `shouldBe` ["AB", "ON", "BC"]
                    map (map (.text) . (.csdCodes)) us `shouldBe` [["4806016"], ["3560090"], ["5915022", "5915025"]]
        it "reports a missing column by name" $
            parseRegistry "x" "registry_id,unit,prov,wave\nR001,A,AB,Done\n" `shouldBe` Left (RegistryMissingColumn "csd_codes")
        it "reports short rows with their line number" $
            parseRegistry "x" "registry_id,unit,prov,wave,csd_codes\nR001,A\n" `shouldBe` Left (RegistryBadRow 2 "too few columns")
        it "reads the real registry: 369 units, R001 is Calgary" $ do
            parsed <- readRegistryFile "config/units.csv"
            case parsed of
                Left err -> expectationFailure (show err)
                Right us -> do
                    length us `shouldBe` 369
                    fmap (\u -> (u.name, u.csdCodes)) (find (\u -> u.registryId.text == "R001") us)
                        `shouldBe` Just ("Calgary", [CsdCode{text = "4806016"}])
    describe "selectUnits" $ do
        let us = [mkUnit "R001" [], mkUnit "R002" [], mkUnit "R003" []]
        it "keeps registry order" $
            fmap (map (.registryId.text)) (selectUnits (Just [RegistryId{text = "R003"}, RegistryId{text = "R001"}]) us)
                `shouldBe` Right ["R001", "R003"]
        it "rejects unknown IDs" $
            fmap length (selectUnits (Just [RegistryId{text = "R009"}]) us) `shouldBe` Left (RegistryUnknownUnits ["R009"])
    describe "unitDirName" $ do
        it "matches the prototype's folder names" $ do
            unitDirName (mkUnit "R328" []){name = "Kenora, Unorganized"} `shouldBe` "R328_Kenora_ Unorganized"
            unitDirName (mkUnit "R010" []){name = "St. John's"} `shouldBe` "R010_St_ John_s"
            unitDirName (mkUnit "R020" []){name = "Québec"} `shouldBe` "R020_Québec"
    describe "csdToUnit" $
        it "gives each CSD to the first unit that lists it" $ hedgehog $ do
            n <- forAll (Gen.int (Range.linear 1 12))
            lists <- forAll (Gen.list (Range.singleton n) (Gen.list (Range.linear 0 4) (Gen.element ["a", "b", "c", "d", "e", "f"])))
            let us = zipWith (\i cs -> mkUnit (T.pack ('R' : show i)) cs) [1 :: Int ..] lists
                expected = Map.fromList [(CsdCode{text = c}, u.registryId) | c <- ["a", "b", "c", "d", "e", "f"], Just u <- [find (elem CsdCode{text = c} . (.csdCodes)) us]]
            csdToUnit us === expected
