-- | 保存義務の記録（FR-RET-001, FR-PRS-003）。
module Application.Command.Compliance.EstablishObligationSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Application.Command.Compliance.EstablishObligation
import Application.Port.Compliance.EstablishObligation
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Reference
import Domain.Book
import Support.AppFixtures
import Support.History

import Domain.Preservation qualified as P


spec :: Spec
spec = describe "establishObligation" $ do
    it "FR-RET-001 establishes the obligation and answers with its period and the rules it used" $ do
        (state, o) <- withObligation
        P.obligationId <$> P.findObligation (P.obligationId o) (bookPreservation state)
            `shouldBe` Just (P.obligationId o)
        P.retentionRefs (P.recordedResult (P.latestRetention o)) `shouldNotBe` []
        P.retentionStatus (fromGregorian 2027 3 1) (P.recordedResult (P.latestRetention o)) `shouldSatisfy` \case
            P.Retaining until' -> until' > fromGregorian 2033 1 1
            _ -> False
    it "collects a period that cannot be read and an unknown evidence" $ do
        s <- bookCreated
        requestErrors (establishObligation (envOn 4) s (EstablishObligationRequest "EVD-00000000" "" other))
            `shouldBe` [UnknownReference "EVD-00000000", MalformedReference ""]
    it "rejects a tax period without a profile through the domain" $ do
        (state, o) <- withObligation
        establishObligation
            (historyEnv 5000)
            state
            ( EstablishObligationRequest
                (displayEvidenceIn (bookEvidence state) (P.obligationEvidence o))
                "1999"
                other
            )
            `shouldSatisfy` isRejected
    where
        other = P.ObligationInput P.OtherDocuments Nothing Nothing Nothing
