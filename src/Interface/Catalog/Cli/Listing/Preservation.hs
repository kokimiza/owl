{-# LANGUAGE TemplateHaskell #-}

-- | 文言：法定保存の状況（措置・書類の区分・所見・要件・問題）（正本は @messages/cli/listing/preservation/@）。
module Interface.Catalog.Cli.Listing.Preservation
    ( PreservationText (..)
    , preservationText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/cli/listing/preservation"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


-- | 列の見出し・項目の名前・値の言葉・知らせ。
data PreservationText
    = ElectronicProfile
    | ScannerProfile
    | BookProfile
    | TaxDocumentProfile
    | ReferenceProfile
    | PendingProfile
    | StatutoryBooksCategory
    | OtherBooksCategory
    | StatementsCategory
    | CashCategory
    | OtherCategory
    | RelatedPartyCategory
    | NotEvaluatedYet
    | RetentionReview
    | RetainUntil Text
    | RetentionExpired Text
    | RetentionNote
    | RequirementsHeading
    | -- | 記録した評価の結果
      NoLongerHolds Text
    | -- | 今の前提で計算した結果
      LapsedHeading Text
    | SatisfiedFinding
    | UnsatisfiedFinding
    | UndeterminedFinding
    | ReqClassified
    | ReqObligation
    | ReqRetention
    | ReqOriginal
    | ReqTamper
    | ReqSearch
    | ReqScannerClass
    | ReqResolution
    | ReqGradation
    | ReqProfile
    | ProbUnclassified
    | ProbNoObligation
    | ProbNotBusiness
    | ProbObligationRuns
    | ProbRetention
    | ProbRule
    | ProbTaxPeriod
    | ProbNoLocation
    | ProbNotVerified
    | ProbNoTamper
    | ProbUnknownTamper
    | ProbNoDeclaration
    | ProbDenied
    | ProbUnanswered
    | ProbBaseSales
    | ProbNoSearch
    | ProbNotByOwl
    | ProbDocumentClass
    | ProbScanMissing
    | ProbColor
    | ReqCondition Text
    | ReqRule Text
    | ProbState Text
    | ProbStale Text
    | ProbSalesExceed Text Text
    | ProbTooLow Int Int
    | ProbScanUnknown Text
    deriving stock (Eq, Show)


preservationText :: Language -> PreservationText -> Text
preservationText lang = \case
    ElectronicProfile -> cellElectronicProfile locale
    ScannerProfile -> cellScannerProfile locale
    BookProfile -> cellBookProfile locale
    TaxDocumentProfile -> cellTaxDocumentProfile locale
    ReferenceProfile -> cellReferenceProfile locale
    PendingProfile -> cellPendingProfile locale
    StatutoryBooksCategory -> cellStatutoryBooksCategory locale
    OtherBooksCategory -> cellOtherBooksCategory locale
    StatementsCategory -> cellStatementsCategory locale
    CashCategory -> cellCashCategory locale
    OtherCategory -> cellOtherCategory locale
    RelatedPartyCategory -> cellRelatedPartyCategory locale
    NotEvaluatedYet -> cellNotEvaluatedYet locale
    RetentionReview -> cellRetentionReview locale
    RetainUntil until' -> cellRetainUntil locale until'
    RetentionExpired until' -> cellRetentionExpired locale until'
    RetentionNote -> cellRetentionNote locale
    RequirementsHeading -> cellRequirementsHeading locale
    NoLongerHolds a -> cellNoLongerHolds locale a
    LapsedHeading a -> cellLapsedHeading locale a
    SatisfiedFinding -> cellSatisfiedFinding locale
    UnsatisfiedFinding -> cellUnsatisfiedFinding locale
    UndeterminedFinding -> cellUndeterminedFinding locale
    ReqClassified -> cellReqClassified locale
    ReqObligation -> cellReqObligation locale
    ReqRetention -> cellReqRetention locale
    ReqOriginal -> cellReqOriginal locale
    ReqTamper -> cellReqTamper locale
    ReqSearch -> cellReqSearch locale
    ReqScannerClass -> cellReqScannerClass locale
    ReqResolution -> cellReqResolution locale
    ReqGradation -> cellReqGradation locale
    ReqProfile -> cellReqProfile locale
    ProbUnclassified -> cellProbUnclassified locale
    ProbNoObligation -> cellProbNoObligation locale
    ProbNotBusiness -> cellProbNotBusiness locale
    ProbObligationRuns -> cellProbObligationRuns locale
    ProbRetention -> cellProbRetention locale
    ProbRule -> cellProbRule locale
    ProbTaxPeriod -> cellProbTaxPeriod locale
    ProbNoLocation -> cellProbNoLocation locale
    ProbNotVerified -> cellProbNotVerified locale
    ProbNoTamper -> cellProbNoTamper locale
    ProbUnknownTamper -> cellProbUnknownTamper locale
    ProbNoDeclaration -> cellProbNoDeclaration locale
    ProbDenied -> cellProbDenied locale
    ProbUnanswered -> cellProbUnanswered locale
    ProbBaseSales -> cellProbBaseSales locale
    ProbNoSearch -> cellProbNoSearch locale
    ProbNotByOwl -> cellProbNotByOwl locale
    ProbDocumentClass -> cellProbDocumentClass locale
    ProbScanMissing -> cellProbScanMissing locale
    ProbColor -> cellProbColor locale
    ReqCondition condition' -> cellReqCondition locale condition'
    ReqRule rule' -> cellReqRule locale rule'
    ProbState state' -> cellProbState locale state'
    ProbStale at' -> cellProbStale locale at'
    ProbSalesExceed actual' limit' -> cellProbSalesExceed locale actual' limit'
    ProbTooLow actual' limit' -> cellProbTooLow locale actual' limit'
    ProbScanUnknown item' -> cellProbScanUnknown locale item'
    where
        locale = localeOf lang
