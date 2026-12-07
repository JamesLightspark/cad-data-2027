module CadData.Phase.AuditMatchSpec (spec) where

import CadData.Phase.AuditMatch (AuditMatchStats (..), MatchLevel (..), NarAddr (..), buildIndex, lookupAudit, matchAudits)
import CadData.Registry.Types (CsdCode (..), RegistryId (..), Unit (..))
import CadData.Source.Nar.Row (csvRecords, field, headerIndex)
import Data.ByteString.Lazy.Char8 qualified as BLC
import Data.Map.Strict qualified as Map
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

narCsv :: BLC.ByteString
narCsv =
    BLC.unlines
        [ "ADDR_GUID,LOC_GUID,APT_NO_LABEL,CIVIC_NO,CIVIC_NO_SUFFIX,OFFICIAL_STREET_NAME,OFFICIAL_STREET_TYPE,OFFICIAL_STREET_DIR,MAIL_POSTAL_CODE"
        , "a1,L1,,123,,MAIN,ST,W,M5V 1A1"
        , "a2,L2,,45,,DE LA GAUCHETIERE,RUE,O,H2Z 1B2"
        , "a3,L3,,10,,OAK,AVE,,M4C 2B2"
        , "a4,L4,,10,,OAK,AVE,,M6P 3C3"
        , "a5,L5,,7,A,ELM,CRES,,M4C 9Z9"
        , "a6,L6,2,99,,KING,ST,E,M5A 1A1"
        , "a7,L6,3,99,,KING,ST,E,M5A 1A1"
        ]

spec :: Spec
spec = describe "Audit_GatherMatch" $ do
    let rows = case csvRecords narCsv of
            h : rs -> (headerIndex h, rs)
            [] -> (headerIndex [], [])
        ix = uncurry buildIndex rows
        lvl a p = let (l, _, _) = lookupAudit ix a p in l
        loc a p = let (_, h, _) = lookupAudit ix a p in fmap (\n -> n.locGuid) h
    it "matches on postal code first" $ do
        lvl "123 Main Street West" "M5V1A1" `shouldBe` LevelPostal
        loc "123 Main Street West" "M5V1A1" `shouldBe` Just "L1"
    it "matches French addresses within the FSA" $
        lvl "45 rue de la Gauchetière Ouest" "H2Z 9X9" `shouldBe` LevelFsa
    it "splits a duplicate street name across FSAs by FSA" $ do
        loc "10 Oak Ave" "M4C 0A0" `shouldBe` Just "L3"
        loc "10 Oak Ave" "M6P 0A0" `shouldBe` Just "L4"
    it "is ambiguous when the FSA does not separate duplicates" $
        lvl "10 Oak Ave" "K1A 0A0" `shouldBe` LevelAmbiguous
    it "falls back to a unique key anywhere in the unit" $
        lvl "123 Main St W" "" `shouldBe` LevelFull
    it "uses the loose key when type or direction is missing" $
        lvl "7A Elm" "M4C 1A1" `shouldBe` LevelLoose
    it "treats several units at one location as one match" $
        loc "99 King St E" "M5A 1A1" `shouldBe` Just "L6"
    it "reports none for unknown or civic-less addresses" $ do
        lvl "500 Nowhere Rd" "M5V 1A1" `shouldBe` LevelNone
        lvl "PO Box 12" "M5V 1A1" `shouldBe` LevelNone
    it "writes audits_matched.csv for audits in the unit's FSAs" $ withSystemTempDirectory "am" $ \tmp -> do
        let u = Unit{registryId = RegistryId{text = "R002"}, name = "Toronto", prov = "ON", wave = "Done", csdCodes = [CsdCode{text = "3520005"}]}
            dir = tmp </> "units" </> "R002_Toronto"
        createDirectoryIfMissing True dir
        BLC.writeFile (dir </> "addresses_nar.csv") narCsv
        BLC.writeFile (tmp </> "extract.csv") $
            BLC.unlines
                [ "EVALUATIONSID,ClientAddr,ClientCity,ClientPCode"
                , "1,123 Main St W,Toronto,M5V 1A1"
                , "2,10 Oak Ave,Toronto,M4C 1A1"
                , "3,1 Far Away Rd,Vancouver,V6B 1A1"
                , "4,500 Nowhere Rd,Toronto,M5V 1A1"
                ]
        r <- matchAudits tmp [tmp </> "extract.csv"] [u]
        case r of
            Right [(_, s)] -> do
                s.auditsInUnit `shouldBe` 3
                s.byLevel `shouldBe` Map.fromList [("postal", 1), ("fsa", 1), ("none", 1)]
                s.matchedLocations `shouldBe` 2
                body <- BLC.readFile (dir </> "audits_matched.csv")
                case csvRecords body of
                    h : out -> do
                        let hi = headerIndex h
                        map (field hi "LOC_GUID") out `shouldBe` ["L1", "L3", ""]
                        map (field hi "MATCH_LEVEL") out `shouldBe` ["postal", "fsa", "none"]
                    [] -> expectationFailure "empty output"
            other -> expectationFailure (show (fmap (map snd) other))
