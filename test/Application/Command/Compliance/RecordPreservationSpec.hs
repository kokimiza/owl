-- | 改ざん防止の措置の記録（FR-ETX-002）。
module Application.Command.Compliance.RecordPreservationSpec (spec) where

import Test.Hspec

import Application.Command.Compliance.RecordPreservation
import Application.Command.Env
import Application.Command.Evidence.RegisterEvidence (registerEvidence)
import Application.Port.Compliance.RecordPreservation
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Reference
import Domain.Book
import Support.AppFixtures

import Domain.Preservation qualified as P


spec :: Spec
spec = describe "recordPreservation" $ do
    it "FR-ETX-002 records who took which measure and when" $ do
        (state, evidence) <- withEvidence
        c <-
            expectCommitted
                (recordPreservation (envOn 5) state (request state evidence (Applied P.TimestampApplied) "付与した"))
        case P.findRecordsOf evidence (bookPreservation (committedState c)) of
            [r] ->
                (P.recordMeasure r, P.recordPerformedAt r, P.recordPerformedBy r, P.recordDetail r)
                    `shouldBe` (P.TamperPrevention P.TimestampApplied, envRecordedAt (envOn 5), envActor (envOn 5), "付与した")
            other -> expectationFailure ("expected one record, got " <> show (length other))
    it "resolves the evidence that holds the regulation, and rejects an unknown one" $ do
        (state, evidence) <- withEvidence
        requestErrors
            (recordPreservation (envOn 5) state (request state evidence (ByRegulation "EVD-00000000") "規程を適用"))
            `shouldBe` [UnknownReference "EVD-00000000"]
    it "rejects a measure without what was done through the domain" $ do
        (state, evidence) <- withEvidence
        recordPreservation (envOn 5) state (request state evidence (Applied P.TimestampApplied) " ")
            `shouldSatisfy` isRejected
    where
        request state evidence = RecordPreservationRequest (displayEvidenceIn (bookEvidence state) evidence) Nothing
        withEvidence = do
            s <- bookCreated
            c <- expectCommitted (registerEvidence (envOn 4) s (evidenceRequest 'b'))
            pure (committedState c, freshId 1 (envOn 4))
