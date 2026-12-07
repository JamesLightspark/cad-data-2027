module CadData.Address.StandardizeSpec (spec) where

import CadData.Address.Standardize (Address (..), canonicalDirection, canonicalType, fullKey, looseKey, normalize, parseFreeText, standardize)
import Data.Text qualified as T
import Hedgehog (forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Address standardization (Address_ProcessFormat / Full Address Cleaning)" $ do
    it "normalizes case, accents and punctuation" $ do
        normalize "  1200, boul. Côte-des-Neiges " `shouldBe` "1200 BOUL COTE-DES-NEIGES"
        normalize "Montée Saint-Hubert" `shouldBe` "MONTEE SAINT-HUBERT"
    it "maps types and directions to one form" $ do
        map canonicalType ["St", "str.", "Blvd", "boul", "Cres", "ch"] `shouldBe` ["STREET", "STREET", "BOULEVARD", "BOULEVARD", "CRESCENT", "CHEMIN"]
        map canonicalDirection ["North", "O", "ouest", "Nord-Est", "sw"] `shouldBe` ["N", "W", "W", "NE", "SW"]
    it "parses English free text with unit and direction" $ do
        parseFreeText "5-123 Main St W" `shouldBe` Address{unitNo = "5", civic = "123", streetName = "MAIN", streetType = "STREET", direction = "W"}
        parseFreeText "Unit 12 450 King Street East" `shouldBe` Address{unitNo = "12", civic = "450", streetName = "KING", streetType = "STREET", direction = "E"}
    it "parses French free text with the type first" $ do
        parseFreeText "45 rue de la Gauchetière O" `shouldBe` Address{unitNo = "", civic = "45", streetName = "GAUCHETIERE", streetType = "RUE", direction = "W"}
        parseFreeText "1200 boul. St-Laurent" `shouldBe` Address{unitNo = "", civic = "1200", streetName = "SAINT-LAURENT", streetType = "BOULEVARD", direction = ""}
    it "keeps a direction-looking word that is the whole street name" $
        parseFreeText "10 North Rd" `shouldBe` Address{unitNo = "", civic = "10", streetName = "NORTH", streetType = "ROAD", direction = ""}
    it "free text and structured NAR fields give the same key" $ do
        fullKey (parseFreeText "123 Main St. W.") `shouldBe` fullKey (standardize "" "123" "Main" "ST" "W")
        fullKey (parseFreeText "45 Rue de la Gauchetière Ouest") `shouldBe` fullKey (standardize "" "45" "de la Gauchetière" "RUE" "O")
        fullKey (parseFreeText "88 Mt Pleasant Rd") `shouldBe` fullKey (standardize "" "88" "Mount Pleasant" "RD" "")
    it "loose key ignores type and direction" $
        looseKey (parseFreeText "123 Main") `shouldBe` looseKey (standardize "" "123" "MAIN" "STREET" "W")
    it "key is stable under case and spacing changes" $ hedgehog $ do
        civicN <- forAll (Gen.int (Range.linear 1 99999))
        name <- forAll (Gen.element ["Main", "Oak", "Maple", "King", "Queen"])
        ty <- forAll (Gen.element [("St", "Street"), ("Ave", "Avenue"), ("Rd", "Road"), ("Cres", "Crescent")])
        dir <- forAll (Gen.element [("", ""), ("W", "West"), ("N", "North")])
        let a = T.unwords (filter (not . T.null) [T.pack (show civicN), name, fst ty, fst dir])
            b = T.toLower (T.intercalate "   " (filter (not . T.null) [T.pack (show civicN), name, snd ty <> ".", snd dir]))
        fullKey (parseFreeText a) === fullKey (parseFreeText b)
