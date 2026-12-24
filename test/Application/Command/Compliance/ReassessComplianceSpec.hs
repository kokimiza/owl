-- | 電子取引データの保存要件の評価のやり直し（FR-ETX-001, FR-PRS-005）。
module Application.Command.Compliance.ReassessComplianceSpec (spec) where

import Test.Hspec

import Application.Command.Compliance.ClassifyEvidence (classifyEvidence)
import Application.Command.Compliance.ReassessCompliance
import Application.Command.Env
import Application.Command.Error (AppError (..))
import Application.Command.Evidence.RegisterEvidence (registerEvidence)
import Application.Port.Compliance.ClassifyEvidence (ClassifyEvidenceRequest (..))
import Application.Port.Compliance.ReassessCompliance
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Reference
import Domain.Book
import Support.AppFixtures

import Domain.Preservation qualified as P


spec :: Spec
spec = describe "reassessCompliance" $ do
    it "FR-PRS-005 keeps an electronic transaction without measures out of the compliant ones" $ do
        s <- bookCreated
        c <- expectCommitted (registerEvidence (envOn 4) s (evidenceRequest 'b'))
        let
            state = committedState c
        classified <-
            expectCommitted
                ( classifyEvidence
                    (envOn 5)
                    state
                    ( ClassifyEvidenceRequest
                        (displayEvidenceIn (bookEvidence state) (freshId 1 (envOn 4)))
                        P.ElectronicTransactionPreservation
                        "電子取引"
                    )
                )
        assessed <-
            expectCommitted
                (reassessCompliance (envOn 6) (committedState classified) (ReassessComplianceRequest Nothing))
        let
            results = map snd (responseReassessed (committedResponse assessed))
        length results `shouldBe` 1
        results `shouldSatisfy` notElem P.Compliant
        -- 評価し直すと、前の評価を置き換える
        again <-
            expectCommitted
                (reassessCompliance (envOn 7) (committedState assessed) (ReassessComplianceRequest Nothing))
        length (P.findAssessmentsOf (freshId 1 (envOn 4)) (bookPreservation (committedState again)))
            `shouldBe` 2
    it "has nothing to record in a book without electronic transactions" $ do
        s <- bookCreated
        reassessCompliance (envOn 4) s (ReassessComplianceRequest Nothing) `shouldSatisfy` \case
            Left NothingToRecord -> True
            _ -> False
    it "rejects an unknown evidence" $ do
        s <- bookCreated
        requestErrors (reassessCompliance (envOn 4) s (ReassessComplianceRequest (Just "EVD-00000000")))
            `shouldBe` [UnknownReference "EVD-00000000"]
