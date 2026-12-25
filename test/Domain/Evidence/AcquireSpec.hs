-- | 取得・置換・取り下げ（設計書 6.3、E1〜E3）のテスト。
module Domain.Evidence.AcquireSpec (spec) where

import Data.Data (dataTypeConstrs, dataTypeOf, showConstr)
import Data.Foldable (traverse_)
import Test.Hspec
import Test.QuickCheck (checkCoverage, cover, elements, forAll, frequency, vectorOf)

import Data.Text qualified as T

import Domain.Evidence
import Domain.Evidence.Fixture
import Support.Fixtures


spec :: Spec
spec = do
    describe "ContentHash（DEC-005：SHA-256 の 16 進 64 桁）" $ do
        it "accepts 64 lowercase hex digits" $ shouldAccept (mkContentHash (T.replicate 64 "a"))
        it "normalizes upper case to lower case" $
            mkContentHash (T.replicate 64 "A") `shouldBe` mkContentHash (T.replicate 64 "a")
        it "rejects a short hash" $ mkContentHash "abc" `shouldBe` Left (InvalidContentHash "abc")
        it "rejects non-hex characters" $
            mkContentHash (T.replicate 64 "g") `shouldBe` Left (InvalidContentHash (T.replicate 64 "g"))
        it "rejects path traversal disguised as a hash" $
            mkContentHash ("../" <> T.replicate 61 "a")
                `shouldBe` Left (InvalidContentHash ("../" <> T.replicate 61 "a"))

    describe "AcquireEvidence（FR-EVD-001, FR-EVD-002, E1）" $ do
        it "registers evidence as current" $ do
            e <- expectEvidence (evd 1) (stateFrom registered)
            (evidenceStatus e, contentHash e, evidenceKind e) `shouldBe` (Current, hashOf 'a', Invoice)
        it "FR-EVD-009 AC-073 keeps the original with its hash, size, type, name and acquisition" $ do
            a <- originalArtifact <$> expectEvidence (evd 1) (stateFrom registered)
            ( artifactId a
                , artifactHash a
                , artifactSize a
                , artifactMediaType a
                , artifactOriginalName a
                , artifactAcquisition a
                )
                `shouldBe` (art 'a', hashOf 'a', 1024, "application/pdf", "invoice.pdf", acquired)
        it "FR-EVD-001 records how the original was obtained, separately from the document kind" $ do
            e <-
                expectEvidence
                    (evd 1)
                    ( stateFrom
                        [ AcquireEvidence
                            (evd 1)
                            (input 'a') {
                                eiKind = CreditNote
                                , eiAcquisition = acquired {acquisitionMethod = ScannedPaper, acquisitionSource = Nothing}
                                }
                        ]
                    )
            (evidenceKind e, acquisitionMethod (artifactAcquisition (originalArtifact e)))
                `shouldBe` (CreditNote, ScannedPaper)
        it "FR-EVD-001 accepts every document kind the requirements list" $
            traverse_
                (\k -> shouldAccept (run [] (AcquireEvidence (evd 1) (input 'a') {eiKind = k})))
                [ Invoice
                , Receipt
                , CreditNote
                , DebitNote
                , DeliveryNote
                , Contract
                , PurchaseOrder
                , BankStatement
                , CardStatement
                , PaymentNotice
                , OtherBusinessDocument "見積書"
                ]
        it "rejects an unnamed other document kind" $
            run [] (AcquireEvidence (evd 1) (input 'a') {eiKind = OtherBusinessDocument " "})
                `shouldRejectWith` EmptyDocumentKind
        it "rejects an unnamed other acquisition method" $
            run
                []
                ( AcquireEvidence
                    (evd 1)
                    (input 'a') {eiAcquisition = acquired {acquisitionMethod = OtherAcquisition ""}}
                )
                `shouldRejectWith` EmptyAcquisitionMethod
        it "rejects an artifact id already used by another original" $
            run registered (AcquireEvidence (evd 3) (input 'c') {eiArtifact = art 'a'})
                `shouldRejectWith` DuplicateArtifactId (art 'a')
        it "E2 offers no command that replaces the original's bytes" $
            [ name
            | c <- dataTypeConstrs (dataTypeOf (WithdrawEvidence (evd 1) why))
            , let
                name = showConstr c
            , any (`T.isInfixOf` T.pack name) ["Replace", "Overwrite", "Edit"]
            ]
                `shouldBe` []
        it "FR-EVD-001 retains the optional note through withdrawal" $ do
            e <-
                expectEvidence
                    (evd 1)
                    (stateFrom [AcquireEvidence (evd 1) (input 'a') {eiNote = Just "原本"}, WithdrawEvidence (evd 1) why])
            evidenceNote e `shouldBe` Just "原本"
        it "E1 rejects the same content registered twice and names the existing evidence" $
            run registered (AcquireEvidence (evd 3) (input 'a')) `shouldRejectWith` DuplicateEvidence (evd 1)
        it "E1 rejects the same content even after the original was withdrawn" $
            run (registered <> [WithdrawEvidence (evd 1) why]) (AcquireEvidence (evd 3) (input 'a'))
                `shouldRejectWith` DuplicateEvidence (evd 1)
        it "rejects a duplicate evidence id" $
            run registered (AcquireEvidence (evd 1) (input 'c')) `shouldRejectWith` DuplicateEvidenceId (evd 1)
        it "rejects an empty original name" $
            run [] (AcquireEvidence (evd 1) (input 'a') {eiOriginalName = " "})
                `shouldRejectWith` EmptyOriginalName
        it "rejects a negative size" $
            run [] (AcquireEvidence (evd 1) (input 'a') {eiSize = -1}) `shouldRejectWith` NegativeSize
        it "accepts an empty file (size 0)" $
            shouldAccept (run [] (AcquireEvidence (evd 1) (input 'a') {eiSize = 0}))
        it "finds evidence by content hash" $
            evidenceId <$> findEvidenceByHash (hashOf 'b') (stateFrom registered) `shouldBe` Just (evd 2)
        it "FR-SCN-001 records the scan facts of a scanned paper original" $ do
            let
                scan =
                    ScanInfo {
                        scanResolutionDpi = Just 300
                        , scanGradationLevels = Just 256
                        , scanColor = Just ColorScan
                        , scanDocumentSize = Just "A4"
                        , scanDevice = Just "複合機"
                        }
                scanned =
                    acquired {
                        acquisitionMethod = ScannedPaper
                        , acquisitionScan = Just scan
                        }
            e <-
                expectEvidence (evd 1) (stateFrom [AcquireEvidence (evd 1) (input 'a') {eiAcquisition = scanned}])
            acquisitionScan (artifactAcquisition (originalArtifact e)) `shouldBe` Just scan
        it "FR-SCN-001 rejects scan facts on a non-scanned original and non-positive scan values" $ do
            let
                scan = ScanInfo (Just 300) (Just 256) (Just ColorScan) Nothing Nothing
            run
                []
                (AcquireEvidence (evd 1) (input 'a') {eiAcquisition = acquired {acquisitionScan = Just scan}})
                `shouldRejectWith` InvalidScanInfo
            run
                []
                ( AcquireEvidence
                    (evd 1)
                    (input 'a') {
                        eiAcquisition =
                            acquired {
                                acquisitionMethod = ScannedPaper
                                , acquisitionScan = Just scan {scanResolutionDpi = Just 0}
                                }
                        }
                )
                `shouldRejectWith` InvalidScanInfo
            run
                []
                ( AcquireEvidence
                    (evd 1)
                    (input 'a') {
                        eiAcquisition =
                            acquired {
                                acquisitionMethod = ScannedPaper
                                , acquisitionScan = Just scan {scanGradationLevels = Just (-1)}
                                }
                        }
                )
                `shouldRejectWith` InvalidScanInfo

    describe "SupersedeEvidence（FR-EVD-006, E2）：内容は置換せず、新しい証憑との関係を残す" $ do
        let
            s = registered <> [SupersedeEvidence (evd 1) (evd 2) (reason "訂正版を受領")]
        it "marks the old evidence as superseded by the new one with the reason" $ do
            e <- expectEvidence (evd 1) (stateFrom s)
            evidenceStatus e `shouldBe` Superseded (evd 2) (reason "訂正版を受領")
        it "keeps the old content and the new evidence current" $ do
            old <- expectEvidence (evd 1) (stateFrom s)
            new <- expectEvidence (evd 2) (stateFrom s)
            (contentHash old, evidenceStatus new) `shouldBe` (hashOf 'a', Current)
        it "rejects superseding with itself" $
            run registered (SupersedeEvidence (evd 1) (evd 1) why) `shouldRejectWith` SameEvidence (evd 1)
        it "rejects an unknown old evidence" $
            run registered (SupersedeEvidence (evd 9) (evd 2) why) `shouldRejectWith` EvidenceNotFound (evd 9)
        it "rejects an unknown new evidence" $
            run registered (SupersedeEvidence (evd 1) (evd 9) why) `shouldRejectWith` EvidenceNotFound (evd 9)
        it "rejects superseding an already superseded evidence" $
            run (s <> [AcquireEvidence (evd 3) (input 'c')]) (SupersedeEvidence (evd 1) (evd 3) why)
                `shouldRejectWith` NotCurrent (evd 1)
        it "rejects a non-current replacement" $
            run (registered <> [WithdrawEvidence (evd 2) why]) (SupersedeEvidence (evd 1) (evd 2) why)
                `shouldRejectWith` NotCurrent (evd 2)

    describe "awaitsConfirmation（確認していない抽出値）" $
        it "FR-EVD-010 E6 抽出したままの記載事項を未確認とし、確認・取下げ・置換えの後は問わない" $ do
            let
                extracted = registered <> [RecordDocumentFields (evd 1) (fields 11000)]
                waiting commands = map evidenceId (filter awaitsConfirmation (findAllEvidence (stateFrom commands)))
            -- 記録がないことは、未確認とは別（もう一方の証憑には抽出値がない）
            waiting extracted `shouldBe` [evd 1]
            -- どれか一つの項目だけでも未確認
            let
                only found = waiting (registered <> [RecordDocumentFields (evd 1) found])
            only noDocumentFields {dfAmount = Just (yen 1)} `shouldBe` [evd 1]
            only noDocumentFields {dfTransactionDate = Just (day 2027 1 1)} `shouldBe` [evd 1]
            only noDocumentFields {dfCounterpartyName = Just "機材商事"} `shouldBe` [evd 1]
            waiting (extracted <> [ConfirmDocumentFields (evd 1) (fields 12100)]) `shouldBe` []
            waiting (extracted <> [WithdrawEvidence (evd 1) why]) `shouldBe` []
            waiting (extracted <> [SupersedeEvidence (evd 1) (evd 2) why]) `shouldBe` []

    describe "WithdrawEvidence（E3）：誤登録は取り下げても記録と関連付けは残る" $ do
        let
            s =
                registered <> [LinkEvidence (lnk 1) (fact 1) (evd 1), WithdrawEvidence (evd 1) (reason "別の取引の資料")]
        it "marks the evidence as withdrawn with the reason" $ do
            e <- expectEvidence (evd 1) (stateFrom s)
            evidenceStatus e `shouldBe` Withdrawn (reason "別の取引の資料")
        it "keeps existing links" $ map linkId (findLinksOf (fact 1) (stateFrom s)) `shouldBe` [lnk 1]
        it "rejects withdrawing twice" $
            run s (WithdrawEvidence (evd 1) why) `shouldRejectWith` NotCurrent (evd 1)
        it "rejects withdrawing an unknown evidence" $
            run s (WithdrawEvidence (evd 9) why) `shouldRejectWith` EvidenceNotFound (evd 9)

    describe "DEC-005 SHA-256 の境界"
        $ it "accepts exactly 64 ASCII hexadecimal digits"
        $ checkCoverage
        $ forAll
            ( frequency
                [ (1, (,) True <$> vectorOf 64 (elements "09aAfF"))
                , (1, (,) False <$> elements [replicate 65 'a', replicate 64 'ａ', replicate 63 '0'])
                ]
            )
        $ \(valid, raw) ->
            cover 40 valid "valid hash" $
                cover 40 (not valid) "invalid hash" $
                    case mkContentHash (T.pack raw) of
                        Right _ -> valid
                        Left _ -> not valid
