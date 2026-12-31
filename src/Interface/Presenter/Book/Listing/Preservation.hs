-- | 法定保存の状況と保存期間（設計書 11.5）
module Interface.Presenter.Book.Listing.Preservation
    ( presentPreservation
    , presentPreservationDetail
    , profileText
    , presentRetention
    )
where

import Data.Maybe (isJust)
import Data.Text (Text)

import Data.Text qualified as T

import Application.Port.Resolve.Reference
import Domain.Book
import Domain.LegalRule
import Interface.Catalog.Cli.Listing
import Interface.Catalog.Cli.Originals (availabilityText, complianceText, erasureProgressText)
import Interface.Catalog.Language (Language)
import Interface.Presenter.Book.Listing.Common
import Interface.Presenter.Book.Listing.LegalRule
import Query.OriginalPlacesView (originalErasureProgress)
import Query.PreservationView

import Domain.Preservation qualified as P
import Domain.Taxpayer qualified as Tax


-- 法定保存・規則 -------------------------------------------------------------

presentPreservation :: Language -> BookState -> [PreservationRow] -> [Text]
presentPreservation lang state rows =
    table
        lang
        [IdColumn, DateColumn, ProfileColumn, ResultColumn, EvaluatedColumn]
        [ [ displayEvidenceIn (bookEvidence state) (rowEvidence r)
          , T.show (rowTransactionDay r)
          , profileText lang (rowProfile r)
          , maybe
                (preservationText lang NotEvaluatedYet)
                (recorded r . complianceText lang . P.complianceResult)
                (rowLatest r)
          , orNone lang (T.show . P.complianceEvaluatedAt) (rowLatest r)
          ]
        | r <- rows
        ]
        <> basisLines lang state (concat [P.complianceRules a | Just a <- map rowLatest rows])
    where
        recorded r text = if isJust (rowLapsed r) then preservationText lang (NoLongerHolds text) else text


-- | 一つの証憑の状況と、要件ごとの所見。
presentPreservationDetail :: Language -> BookState -> PreservationRow -> [Text]
presentPreservationDetail lang state row =
    presentPreservation lang state [row]
        <> [ erasureProgressText lang progress
           | Just progress <- [originalErasureProgress (rowEvidence row) state]
           ]
        <> case rowLatest row of
            Nothing -> []
            Just a -> preservationText lang RequirementsHeading : map finding (P.complianceFindings a)
        <> case rowLapsed row of
            Nothing -> []
            Just current ->
                preservationText lang (LapsedHeading (complianceText lang (P.evaluatedResult current)))
                    : map finding (P.evaluatedFindings current)
    where
        finding = \case
            P.Satisfied r -> say lang (Pair (requirement r) (preservationText lang SatisfiedFinding))
            P.Unsatisfied r p ->
                say lang (Pair (requirement r) (joinedText [preservationText lang UnsatisfiedFinding, problem p]))
            P.Undetermined r p ->
                say lang (Pair (requirement r) (joinedText [preservationText lang UndeterminedFinding, problem p]))
        requirement =
            preservationText lang . \case
                P.ClassifiedRequirement -> ReqClassified
                P.ObligationRequirement -> ReqObligation
                P.RetentionRequirement -> ReqRetention
                P.OriginalRequirement -> ReqOriginal
                P.TamperRequirement -> ReqTamper
                P.SearchRequirement -> ReqSearch
                P.ScannerClassRequirement -> ReqScannerClass
                P.ScannerResolutionRequirement -> ReqResolution
                P.ScannerGradationRequirement -> ReqGradation
                P.DeclaredCondition (Condition c) -> ReqCondition c
                P.RuleRequirement i -> ReqRule (ruleIdText i)
                P.ProfileRequirement _ -> ReqProfile
        problem =
            preservationText lang . \case
                P.Unclassified -> ProbUnclassified
                P.NoObligation -> ProbNoObligation
                P.OutsideBusinessRules -> ProbNotBusiness
                P.ObligationStillRunning -> ProbObligationRuns
                P.RetentionProblem _ -> ProbRetention
                P.RuleProblem _ -> ProbRule
                P.UnexpectedRuleValue _ -> ProbRule
                P.TaxPeriodUnknown -> ProbTaxPeriod
                P.NoOriginalLocation -> ProbNoLocation
                P.OriginalState availability -> ProbState (availabilityText lang availability)
                P.OriginalNotVerified -> ProbNotVerified
                P.VerificationStale at -> ProbStale (T.show at)
                P.NoTamperMeasure -> ProbNoTamper
                P.UnrecognizedTamperMeasure -> ProbUnknownTamper
                P.NoDeclaration -> ProbNoDeclaration
                P.ConditionDenied -> ProbDenied
                P.ConditionUnanswered -> ProbUnanswered
                P.BaseSalesUnknown -> ProbBaseSales
                P.BaseSalesExceed actual limit -> ProbSalesExceed (yen actual) (yen limit)
                P.SearchItemsUnconfirmed _ -> ProbNoSearch
                P.NotEvaluatedByOwl -> ProbNotByOwl
                P.DocumentClassUnknown -> ProbDocumentClass
                P.ScanInfoMissing -> ProbScanMissing
                P.ScanValueUnknown item -> ProbScanUnknown item
                P.ResolutionTooLow actual limit -> ProbTooLow actual limit
                P.GradationTooLow actual limit -> ProbTooLow actual limit
                P.ColorScanRequired -> ProbColor


profileText :: Language -> P.PreservationProfile -> Text
profileText lang =
    preservationText lang . \case
        P.ElectronicTransactionPreservation -> ElectronicProfile
        P.ScannerPreservation -> ScannerProfile
        P.ElectronicBookPreservation -> BookProfile
        P.TaxDocumentPreservation -> TaxDocumentProfile
        P.NonStatutoryReference -> ReferenceProfile
        P.PendingClassification -> PendingProfile


presentRetention :: Language -> BookState -> [RetentionRow] -> [Text]
presentRetention lang state rows =
    table
        lang
        [ObligationColumn, EvidenceColumn, PeriodColumn, CategoryColumn, UntilColumn]
        [ [ displayObligationIn (bookPreservation state) (P.obligationId o)
          , displayEvidenceIn (bookEvidence state) (P.obligationEvidence o)
          , Tax.taxPeriodText (P.obligationPeriod o)
          , preservationText lang case P.obligationCategory (P.obligationInput o) of
                P.StatutoryBooks -> StatutoryBooksCategory
                P.OtherBooks -> OtherBooksCategory
                P.FinancialStatements -> StatementsCategory
                P.CashTransactionDocuments -> CashCategory
                P.OtherDocuments -> OtherCategory
                P.RelatedPartySpecifiedMatters -> RelatedPartyCategory
          , preservationText lang case retentionState r of
                P.Retaining until' -> RetainUntil (T.show until')
                P.Expired until' -> RetentionExpired (T.show until')
                P.RetentionNeedsReview _ -> RetentionReview
          ]
        | r <- rows
        , let
            o = retentionOf r
        ]
        <> basisLines
            lang
            state
            (concat [P.retentionRefs (P.recordedResult (P.latestRetention (retentionOf r))) | r <- rows])
        <> [preservationText lang RetentionNote | not (null rows)]
