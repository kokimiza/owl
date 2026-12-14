module Application.Port.Compliance.RecordInspectionExport (InspectionRequest (..)) where

import Data.List.NonEmpty (NonEmpty)

import Domain.Evidence (EvidenceId)
import Domain.Shared.DateRange (DateRange)
import Domain.Storage (VerificationResult)


data InspectionRequest = InspectionRequest DateRange (NonEmpty (EvidenceId, VerificationResult))
