-- | 記載事項と取引先への関連付け（設計書 6.3、E6・MS4）のテスト。
module Domain.Evidence.FieldSpec (spec) where

import Test.Hspec

import Domain.Evidence
import Domain.Evidence.Fixture
import Domain.Master.Counterparty (CounterpartyProblem (..))
import Support.Fixtures


spec :: Spec
spec = do
    describe "記載事項（FR-EVD-010, E6）：抽出値と確認値を区別する" $ do
        it "a field nobody recorded is NotRecorded" $ do
            e <- expectEvidence (evd 1) (stateFrom registered)
            readField dfAmount e `shouldBe` NotRecorded
        it "an extracted value is shown as unconfirmed, not as confirmed" $ do
            e <-
                expectEvidence (evd 1) (stateFrom (registered <> [RecordDocumentFields (evd 1) (fields 11000)]))
            (readField dfAmount e, readField dfCounterpartyName e)
                `shouldBe` (UnconfirmedValue (yen 11000), UnconfirmedValue "機材商事")
        it "a confirmed value takes precedence over the extracted one" $ do
            e <-
                expectEvidence
                    (evd 1)
                    ( stateFrom
                        ( registered
                            <> [RecordDocumentFields (evd 1) (fields 11000), ConfirmDocumentFields (evd 1) (fields 12100)]
                        )
                    )
            (readField dfAmount e, extractedFields e)
                `shouldBe` (ConfirmedValue (yen 12100), Just (fields 11000))
        it "a confirmation that leaves a field empty does not fall back to the extracted value" $ do
            e <-
                expectEvidence
                    (evd 1)
                    ( stateFrom
                        ( registered
                            <> [ RecordDocumentFields (evd 1) (fields 11000) {dfIssuer = Just "誤読"}
                               , ConfirmDocumentFields (evd 1) (fields 11000)
                               ]
                        )
                    )
            readField dfIssuer e `shouldBe` NotRecorded
        it "E6 a correction is a new confirmation and keeps the earlier one" $ do
            e <-
                expectEvidence
                    (evd 1)
                    ( stateFrom
                        ( registered
                            <> [ConfirmDocumentFields (evd 1) (fields 11000), ConfirmDocumentFields (evd 1) (fields 12100)]
                        )
                    )
            (readField dfAmount e, fieldConfirmations e)
                `shouldBe` (ConfirmedValue (yen 12100), [fields 12100, fields 11000])
        it "records the registration number as written" $ do
            e <-
                expectEvidence
                    (evd 1)
                    ( stateFrom
                        ( registered
                            <> [ConfirmDocumentFields (evd 1) noDocumentFields {dfRegistrationNumber = Just "T1234567890123"}]
                        )
                    )
            readField dfRegistrationNumber e `shouldBe` ConfirmedValue "T1234567890123"
        it "keeps the fields of a withdrawn evidence readable, and still accepts them" $
            shouldAccept
                (run (registered <> [WithdrawEvidence (evd 1) why]) (ConfirmDocumentFields (evd 1) (fields 1)))
        it "rejects fields with nothing written" $ do
            run registered (RecordDocumentFields (evd 1) noDocumentFields)
                `shouldRejectWith` EmptyDocumentFields
            run registered (ConfirmDocumentFields (evd 1) noDocumentFields)
                `shouldRejectWith` EmptyDocumentFields
        it "rejects fields of an unknown evidence" $ do
            run registered (RecordDocumentFields (evd 9) (fields 1)) `shouldRejectWith` EvidenceNotFound (evd 9)
            run registered (ConfirmDocumentFields (evd 9) (fields 1))
                `shouldRejectWith` EvidenceNotFound (evd 9)

    describe "ChangeEvidenceCounterparty（FR-MST-004 MS4）：取引先マスタへの関連付け" $ do
        it "有効な取引先を関連付ける" $ do
            e <-
                expectEvidence
                    (evd 1)
                    (stateFrom (registered <> [ChangeEvidenceCounterparty (evd 1) (Just supplier) why]))
            evidenceCounterparty e `shouldBe` Just supplier
        it "取得したばかりの証憑には取引先がない" $ do
            e <- expectEvidence (evd 1) (stateFrom registered)
            evidenceCounterparty e `shouldBe` Nothing
        it "関連付けは書類の記載事項（原文）を変えない" $ do
            e <-
                expectEvidence
                    (evd 1)
                    ( stateFrom
                        ( registered
                            <> [ConfirmDocumentFields (evd 1) (fields 100), ChangeEvidenceCounterparty (evd 1) (Just supplier) why]
                        )
                    )
            readField dfCounterpartyName e `shouldBe` ConfirmedValue "機材商事"
        it "未登録の取引先を拒否する" $
            run registered (ChangeEvidenceCounterparty (evd 1) (Just (mkId 9)) why)
                `shouldRejectWith` EvidenceCounterpartyUnavailable (mkId 9) UnknownCounterparty
        it "取得と同時に結べるのは、登録があり有効な取引先だけ" $ do
            let
                acquire party = AcquireEvidence (evd 1) (input 'a') {eiCounterparty = Just party}
            e <- expectEvidence (evd 1) (stateFrom [acquire supplier])
            evidenceCounterparty e `shouldBe` Just supplier
            run [] (acquire (mkId 9))
                `shouldRejectWith` EvidenceCounterpartyUnavailable (mkId 9) UnknownCounterparty
            run [] (acquire retired)
                `shouldRejectWith` EvidenceCounterpartyUnavailable retired InactiveCounterparty
        it "無効化した取引先の新しい関連付けを拒否する" $
            run registered (ChangeEvidenceCounterparty (evd 1) (Just retired) why)
                `shouldRejectWith` EvidenceCounterpartyUnavailable retired InactiveCounterparty
        it "関連付けを外せる" $
            run
                [AcquireEvidence (evd 1) (input 'a'), ChangeEvidenceCounterparty (evd 1) (Just supplier) why]
                (ChangeEvidenceCounterparty (evd 1) Nothing why)
                `shouldBe` Right [EvidenceCounterpartyChanged (evd 1) Nothing why]
        it "同じ取引先への変更を拒否する" $
            run
                [AcquireEvidence (evd 1) (input 'a'), ChangeEvidenceCounterparty (evd 1) (Just supplier) why]
                (ChangeEvidenceCounterparty (evd 1) (Just supplier) why)
                `shouldRejectWith` EvidenceCounterpartyUnchanged (evd 1)
        it "存在しない証憑を拒否する" $
            run registered (ChangeEvidenceCounterparty (evd 9) (Just supplier) why)
                `shouldRejectWith` EvidenceNotFound (evd 9)
