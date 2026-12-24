-- | 保存区分の記録（FR-PRS-001）。
module Application.Command.Compliance.ClassifyEvidenceSpec (spec) where

import Test.Hspec

import Application.Command.Compliance.ClassifyEvidence
import Application.Command.Env
import Application.Command.Evidence.RegisterEvidence (registerEvidence)
import Application.Port.Compliance.ClassifyEvidence
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Reference
import Domain.Book
import Support.AppFixtures

import Domain.Preservation qualified as P


spec :: Spec
spec = describe "classifyEvidence" $ do
    it "FR-PRS-001 records the category chosen by the user, once" $ do
        (state, evidence) <- withEvidence
        let
            request =
                ClassifyEvidenceRequest
                    (displayEvidenceIn (bookEvidence state) evidence)
                    P.NonStatutoryReference
                    "控え"
        c <- expectCommitted (classifyEvidence (envOn 5) state request)
        (P.classifiedProfile <$> P.findClassification evidence (bookPreservation (committedState c)))
            `shouldBe` Just P.NonStatutoryReference
        classifyEvidence (envOn 6) (committedState c) request `shouldSatisfy` isRejected
    it "requires a reason" $ do
        (state, evidence) <- withEvidence
        requestErrors
            ( classifyEvidence
                (envOn 5)
                state
                (ClassifyEvidenceRequest (displayEvidenceIn (bookEvidence state) evidence) P.NonStatutoryReference "")
            )
            `shouldBe` [EmptyReason "理由"]
    where
        withEvidence = do
            s <- bookCreated
            c <- expectCommitted (registerEvidence (envOn 4) s (evidenceRequest 'b'))
            pure (committedState c, freshId 1 (envOn 4))
