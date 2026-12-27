-- | 共通の値と、基本の型の、型と欄の扱い。
module Query.Export.Classification.Shared
    ( sharedFields
    )
where

import Query.Export.Classification.Field


sharedFields :: [TypeFields]
sharedFields =
    [ shown "Domain.Shared.Actor.Actor" ["Rule", "System", "User"]
    , shown
        "Domain.Shared.Change.ChangeCategory"
        [ "ErrorCorrection"
        , "EstimateChange"
        , "NotAnAccountingChange"
        , "PolicyChange"
        , "PresentationChange"
        ]
    , shown "Domain.Shared.Check.CheckResult" ["checkFindings", "checkId", "checkStatus"]
    , shown
        "Domain.Shared.Check.CheckStatus"
        [ "Error"
        , "Info"
        , "NotApplicable"
        , "NotChecked"
        , "Passed"
        , "Warning"
        ]
    , shown "Domain.Shared.Check.Finding" ["Finding", "TaxAssessmentFinding", "TaxPeriodFinding"]
    , shown "Domain.Shared.DateRange.DateRange" ["DateRange"]
    , shown "Domain.Shared.Digest.Algorithm" ["Sha256"]
    , shown "Domain.Shared.Digest.Digest" ["digestAlg", "digestHex"]
    , shown "Domain.Shared.Epoch.Epoch" ["Epoch"]
    , shown "Domain.Shared.Id.Id" ["Id"]
    , shown "Domain.Shared.Id.LineId" ["LineId"]
    , shown "Domain.Shared.Id.PolicyId" ["PolicyId"]
    , shown "Domain.Shared.Id.PolicyRef" ["PolicyRef"]
    , shown "Domain.Shared.Money.Money" ["currency", "minor"]
    , shown "Domain.Shared.Money.Positive" ["Positive"]
    , shown "Domain.Shared.Money.RoundingMethod" ["Down", "HalfEven", "HalfUp", "Up"]
    , shown "Domain.Shared.Money.RoundingResult" ["exact", "method", "rounded"]
    , shown "Domain.Shared.Reason.Reason" ["Reason"]
    , shown
        "Domain.Shared.Ref.EntityRef"
        [ "RefAccount"
        , "RefAssessment"
        , "RefClearing"
        , "RefClose"
        , "RefContract"
        , "RefCounterparty"
        , "RefDecision"
        , "RefEvidence"
        , "RefFact"
        , "RefImport"
        , "RefJournal"
        , "RefLine"
        , "RefObservation"
        , "RefOffice"
        , "RefPolicy"
        , "RefReconciliation"
        , "RefReport"
        , "RefResource"
        , "RefSubaccount"
        ]
    , shown "GHC.Internal.Base.NonEmpty" [":|"]
    , shown "GHC.Internal.Data.Either.Either" ["Left", "Right"]
    , shown "Domain.Shared.Money.Currency" ["JPY"]
    , shown "GHC.Real.Ratio" [":%"]
    ]
