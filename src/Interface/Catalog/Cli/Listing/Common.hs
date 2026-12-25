{-# LANGUAGE TemplateHaskell #-}

-- | 文言：一覧と詳細に共通する見出し・値・注意（正本は @messages/cli/listing/common/@）。
module Interface.Catalog.Cli.Listing.Common
    ( ListingText (..)
    , listingText
    , columnGap
    , nameSeparator
    , numericSymbols
    , reviewCommand
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Query.RecordSearch (ReviewReason (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/cli/listing/common"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


-- | 列の見出し・項目の名前・値の言葉・知らせ。
data ListingText
    = IdColumn
    | ObligationColumn
    | EvidenceColumn
    | KindColumn
    | DateColumn
    | LabelColumn
    | AmountColumn
    | StatusColumn
    | AccountColumn
    | SubaccountColumn
    | CounterpartyColumn
    | DueColumn
    | OriginalColumn
    | SettledColumn
    | RemainingColumn
    | OverdueColumn
    | SideColumn
    | DebitColumn
    | CreditColumn
    | BalanceColumn
    | PeriodColumn
    | FromColumn
    | ToColumn
    | YearColumn
    | ReasonColumn
    | CommandColumn
    | MemoColumn
    | MonthColumn
    | ChargeColumn
    | PostedColumn
    | CarryingColumn
    | FilingColumn
    | TaxpayerTypeColumn
    | ConsumptionTaxColumn
    | InvoiceColumn
    | MethodColumn
    | RuleSetColumn
    | ResultColumn
    | EvaluatedColumn
    | ProfileColumn
    | CategoryColumn
    | UntilColumn
    | RuleColumn
    | CheckColumn
    | EffectiveColumn
    | ValueColumn
    | ConditionColumn
    | StorageColumn
    | LocatorColumn
    | AvailabilityColumn
    | ObservedColumn
    | VerifiedColumn
    | CustodianColumn
    | CapabilityColumn
    | MatchColumn
    | CheckIdColumn
    | FindingsColumn
    | CodeColumn
    | NameColumn
    | CostColumn
    | AcquiredColumn
    | AvailableColumn
    | SerialColumn
    | LifeColumn
    | ResidualColumn
    | ItemsColumn
    | ContractColumn
    | KnownColumn
    | RevisionColumn
    | LegalNameColumn
    | BusinessNameColumn
    | BaseSalesColumn
    | BaseTaxableColumn
    | FileColumn
    | CoverageColumn
    | StatementBalanceColumn
    | LedgerBalanceColumn
    | DifferenceColumn
    | UnexplainedColumn
    | UnmatchedColumn
    | RoundingItem
    | ThresholdItem
    | TransitionItem
    | DecisionRulesItem
    | ProspectiveValue
    | RetrospectiveValue
    | RoundDownValue
    | RoundUpValue
    | RoundHalfUpValue
    | RoundHalfEvenValue
    | NoValue
    | OriginalRemoved
    | YesValue
    | NoAnswer
    | OpenPeriod
    | ClosedPeriod
    | PassedCheck
    | InfoCheck
    | WarningCheck
    | ErrorCheck
    | UncheckedCheck
    | NotApplicableCheck
    | NoSubaccount
    | TotalRow
    | ReviewDraftFact
    | ReviewProposedDecision
    | ReviewProposedAssessment
    | ReviewStaleDecision
    | ReviewStaleAssessment
    | ReviewDraftJournal
    | MatchAmount
    | MatchCounterparty
    | MatchDescription
    | ObservationMatchHint
    | FactMatchHint
    | NoRows
    | NothingToReview
    | NoTaxpayer
    | NoRules
    | NotAuthority
    | ObservationNote
    | DivergedNote
    | -- | 試算表の金額の符号
      SignNote
    | ProvisionalNote
    | DraftsIncludedNote
    | ClosingReady
    | ClosingBlocked
    | ClosingAcknowledge
    | WrongKind
    | BadReportRange
    | KnownNote
    | LinesHeading
    | FiguresHeading
    | RowsHeading
    | EstimatesHeading
    | UnresolvedStatus
    | DuplicateStatus
    | IdentifiedStatus
    | IgnoredStatus
    | DeadlineRuleValue
    | AllocationOrderValue
    | YearsValue Int
    | PercentValue Text
    | RowCount Int
    | Pair Text Text
    | AsOfNote Text
    | RangeNote Text Text
    | PolicyNote Text
    | MatchDate Int
    | MatchReference Text
    | UnknownPeriod Text
    | BadReference Text
    deriving stock (Eq, Show)


listingText :: Language -> ListingText -> Text
listingText lang = \case
    IdColumn -> cellIdColumn locale
    ObligationColumn -> cellObligationColumn locale
    EvidenceColumn -> cellEvidenceColumn locale
    KindColumn -> cellKindColumn locale
    DateColumn -> cellDateColumn locale
    LabelColumn -> cellLabelColumn locale
    AmountColumn -> cellAmountColumn locale
    StatusColumn -> cellStatusColumn locale
    AccountColumn -> cellAccountColumn locale
    SubaccountColumn -> cellSubaccountColumn locale
    CounterpartyColumn -> cellCounterpartyColumn locale
    DueColumn -> cellDueColumn locale
    OriginalColumn -> cellOriginalColumn locale
    SettledColumn -> cellSettledColumn locale
    RemainingColumn -> cellRemainingColumn locale
    OverdueColumn -> cellOverdueColumn locale
    SideColumn -> cellSideColumn locale
    DebitColumn -> cellDebitColumn locale
    CreditColumn -> cellCreditColumn locale
    BalanceColumn -> cellBalanceColumn locale
    PeriodColumn -> cellPeriodColumn locale
    FromColumn -> cellFromColumn locale
    ToColumn -> cellToColumn locale
    YearColumn -> cellYearColumn locale
    ReasonColumn -> cellReasonColumn locale
    CommandColumn -> cellCommandColumn locale
    MemoColumn -> cellMemoColumn locale
    MonthColumn -> cellMonthColumn locale
    ChargeColumn -> cellChargeColumn locale
    PostedColumn -> cellPostedColumn locale
    CarryingColumn -> cellCarryingColumn locale
    FilingColumn -> cellFilingColumn locale
    TaxpayerTypeColumn -> cellTaxpayerTypeColumn locale
    ConsumptionTaxColumn -> cellConsumptionTaxColumn locale
    InvoiceColumn -> cellInvoiceColumn locale
    MethodColumn -> cellMethodColumn locale
    RuleSetColumn -> cellRuleSetColumn locale
    ResultColumn -> cellResultColumn locale
    EvaluatedColumn -> cellEvaluatedColumn locale
    ProfileColumn -> cellProfileColumn locale
    CategoryColumn -> cellCategoryColumn locale
    UntilColumn -> cellUntilColumn locale
    RuleColumn -> cellRuleColumn locale
    CheckColumn -> cellCheckColumn locale
    EffectiveColumn -> cellEffectiveColumn locale
    ValueColumn -> cellValueColumn locale
    ConditionColumn -> cellConditionColumn locale
    StorageColumn -> cellStorageColumn locale
    LocatorColumn -> cellLocatorColumn locale
    AvailabilityColumn -> cellAvailabilityColumn locale
    ObservedColumn -> cellObservedColumn locale
    VerifiedColumn -> cellVerifiedColumn locale
    CustodianColumn -> cellCustodianColumn locale
    CapabilityColumn -> cellCapabilityColumn locale
    MatchColumn -> cellMatchColumn locale
    CheckIdColumn -> cellCheckIdColumn locale
    FindingsColumn -> cellFindingsColumn locale
    CodeColumn -> cellCodeColumn locale
    NameColumn -> cellNameColumn locale
    CostColumn -> cellCostColumn locale
    AcquiredColumn -> cellAcquiredColumn locale
    AvailableColumn -> cellAvailableColumn locale
    SerialColumn -> cellSerialColumn locale
    LifeColumn -> cellLifeColumn locale
    ResidualColumn -> cellResidualColumn locale
    ItemsColumn -> cellItemsColumn locale
    ContractColumn -> cellContractColumn locale
    KnownColumn -> cellKnownColumn locale
    RevisionColumn -> cellRevisionColumn locale
    LegalNameColumn -> cellLegalNameColumn locale
    BusinessNameColumn -> cellBusinessNameColumn locale
    BaseSalesColumn -> cellBaseSalesColumn locale
    BaseTaxableColumn -> cellBaseTaxableColumn locale
    FileColumn -> cellFileColumn locale
    CoverageColumn -> cellCoverageColumn locale
    StatementBalanceColumn -> cellStatementBalanceColumn locale
    LedgerBalanceColumn -> cellLedgerBalanceColumn locale
    DifferenceColumn -> cellDifferenceColumn locale
    UnexplainedColumn -> cellUnexplainedColumn locale
    UnmatchedColumn -> cellUnmatchedColumn locale
    RoundingItem -> cellRoundingItem locale
    ThresholdItem -> cellThresholdItem locale
    TransitionItem -> cellTransitionItem locale
    DecisionRulesItem -> cellDecisionRulesItem locale
    ProspectiveValue -> cellProspectiveValue locale
    RetrospectiveValue -> cellRetrospectiveValue locale
    RoundDownValue -> cellRoundDownValue locale
    RoundUpValue -> cellRoundUpValue locale
    RoundHalfUpValue -> cellRoundHalfUpValue locale
    RoundHalfEvenValue -> cellRoundHalfEvenValue locale
    NoValue -> cellNoValue locale
    OriginalRemoved -> cellOriginalRemoved locale
    YesValue -> cellYesValue locale
    NoAnswer -> cellNoAnswer locale
    OpenPeriod -> cellOpenPeriod locale
    ClosedPeriod -> cellClosedPeriod locale
    PassedCheck -> cellPassedCheck locale
    InfoCheck -> cellInfoCheck locale
    WarningCheck -> cellWarningCheck locale
    ErrorCheck -> cellErrorCheck locale
    UncheckedCheck -> cellUncheckedCheck locale
    NotApplicableCheck -> cellNotApplicableCheck locale
    NoSubaccount -> cellNoSubaccount locale
    TotalRow -> cellTotalRow locale
    ReviewDraftFact -> cellReviewDraftFact locale
    ReviewProposedDecision -> cellReviewProposedDecision locale
    ReviewProposedAssessment -> cellReviewProposedAssessment locale
    ReviewStaleDecision -> cellReviewStaleDecision locale
    ReviewStaleAssessment -> cellReviewStaleAssessment locale
    ReviewDraftJournal -> cellReviewDraftJournal locale
    MatchAmount -> cellMatchAmount locale
    MatchCounterparty -> cellMatchCounterparty locale
    MatchDescription -> cellMatchDescription locale
    ObservationMatchHint -> cellObservationMatchHint locale
    FactMatchHint -> cellFactMatchHint locale
    NoRows -> cellNoRows locale
    NothingToReview -> cellNothingToReview locale
    NoTaxpayer -> cellNoTaxpayer locale
    NoRules -> cellNoRules locale
    NotAuthority -> cellNotAuthority locale
    ObservationNote -> cellObservationNote locale
    DivergedNote -> cellDivergedNote locale
    SignNote -> cellSignNote locale
    ProvisionalNote -> cellProvisionalNote locale
    DraftsIncludedNote -> cellDraftsIncludedNote locale
    ClosingReady -> cellClosingReady locale
    ClosingBlocked -> cellClosingBlocked locale
    ClosingAcknowledge -> cellClosingAcknowledge locale
    WrongKind -> cellWrongKind locale
    BadReportRange -> cellBadReportRange locale
    KnownNote -> cellKnownNote locale
    LinesHeading -> cellLinesHeading locale
    FiguresHeading -> cellFiguresHeading locale
    RowsHeading -> cellRowsHeading locale
    EstimatesHeading -> cellEstimatesHeading locale
    UnresolvedStatus -> cellUnresolvedStatus locale
    DuplicateStatus -> cellDuplicateStatus locale
    IdentifiedStatus -> cellIdentifiedStatus locale
    IgnoredStatus -> cellIgnoredStatus locale
    DeadlineRuleValue -> cellDeadlineRuleValue locale
    AllocationOrderValue -> cellAllocationOrderValue locale
    YearsValue years' -> cellYearsValue locale years'
    PercentValue rate' -> cellPercentValue locale rate'
    RowCount count' -> cellRowCount locale count'
    Pair label' value' -> cellPair locale label' value'
    AsOfNote date' -> cellAsOfNote locale date'
    RangeNote from' to' -> cellRangeNote locale from' to'
    PolicyNote policies' -> cellPolicyNote locale policies'
    MatchDate days' -> cellMatchDate locale days'
    MatchReference reference' -> cellMatchReference locale reference'
    UnknownPeriod period' -> cellUnknownPeriod locale period'
    BadReference reference' -> cellBadReference locale reference'
    where
        locale = localeOf lang


-- | 表の列の間。
columnGap :: Text
columnGap = "  "


-- | 科目のコードと名前、複数の値の間。
nameSeparator :: Text
nameSeparator = " "


-- | 数値の欄に現れる、数字以外の文字（桁区切り・符号）。
numericSymbols :: [Char]
numericSymbols = ",-+"


-- | 未確定の事項を確定する次のコマンド（言語に依存しない）。
reviewCommand :: ReviewReason -> Text -> Text
reviewCommand reason shown = case reason of
    DraftFactReason -> "owl event confirm " <> shown
    ProposedDecisionReason -> "owl decide confirm " <> shown
    ProposedAssessmentReason -> "owl assess confirm " <> shown
    StaleDecisionReason -> "owl show " <> shown
    StaleAssessmentReason -> "owl show " <> shown
    DraftJournalReason -> "owl post " <> shown
