module Application.Command.Compliance.RecordInspectionExportSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Application.Command.Compliance.RecordInspectionExport
import Application.Command.Env
import Application.Command.Evidence.RegisterEvidence (registerEvidence)
import Application.Port.Compliance.RecordInspectionExport
import Domain.Event (DomainEvent (..))
import Domain.Shared.DateRange (mkDateRange)
import Support.AppFixtures (bookCreated, envOn, evidenceRequest, expectCommitted)

import Domain.Preservation qualified as P
import Domain.Storage qualified as S


spec :: Spec
spec = describe "recordInspectionExport" do
    it "FR-INS-004 retains the period and the failure without a successful measure" do
        state <- bookCreated
        let
            day = fromGregorian 2026 2 28
            key = freshId 1 (envOn 2)
            failure = S.Failed S.HashMismatch
        period <- maybe (fail "invalid dates") pure (mkDateRange day day)
        acquired <- expectCommitted (registerEvidence (envOn 2) state (evidenceRequest 'b'))
        let
            request = InspectionRequest period ((key, failure) :| [])
        recorded <- expectCommitted (recordInspectionExport (envOn 3) (committedState acquired) request)
        committedEvents recorded
            `shouldBe` (PreservationEvent (P.InspectionExported period key failure) :| [])
