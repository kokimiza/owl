{-# LANGUAGE TemplateHaskell #-}

{- | 文言：記録を読むコマンド（一覧・検索・報告・法定保存、設計書 11.2）。
文言の正本は @messages/cli/listing/@ の JSON 定義。
-}
module Interface.Catalog.Cli.Listing
    ( ListingText (..)
    , listingText
    , columnGap
    , nameSeparator
    , numericSymbols
    , checkName
    , reviewCommand
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Query.RecordSearch (ReviewReason (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/cli/listing"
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
    | SourceColumn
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
    | CorrectionColumn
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
    | BlueFiling
    | WhiteFiling
    | IndividualType
    | CorporationType
    | TaxableStatus
    | ExemptStatus
    | NotRegisteredInvoice
    | GeneralMethod
    | SimplifiedMethod
    | TwoTenthsMethod
    | ThreeTenthsMethod
    | MethodUndecided
    | ElectronicProfile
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
    | RetentionNote
    | ObservationNote
    | DivergedNote
    | -- | 試算表の金額の符号
      SignNote
    | ProvisionalNote
    | DraftsIncludedNote
    | ClosingReady
    | ClosingBlocked
    | ClosingAcknowledge
    | NoClosingPeriod
    | WrongKind
    | BadReportRange
    | KnownNote
    | RequirementsHeading
    | SatisfiedFinding
    | UnsatisfiedFinding
    | UndeterminedFinding
    | LinesHeading
    | FiguresHeading
    | RowsHeading
    | EstimatesHeading
    | LocationsHeading
    | UnresolvedStatus
    | DuplicateStatus
    | IdentifiedStatus
    | IgnoredStatus
    | DeadlineRuleValue
    | AllocationOrderValue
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
    | CheckInt01
    | CheckInt02
    | CheckInt03
    | CheckInt04
    | CheckInt06
    | CheckInt07
    | CheckInt08
    | CheckJnl01
    | CheckObs01
    | CheckObs02
    | CheckEvt01
    | CheckDec01
    | CheckDec02
    | CheckRec01
    | CheckRec02
    | CheckRec03
    | CheckRec04
    | CheckAst01
    | CheckPol01
    | CheckOpn01
    | CheckChg01
    | CheckChg02
    | CheckMst01
    | CheckMst02
    | CheckMst03
    | CheckEvd01
    | CheckEvd02
    | CheckEvd03
    | CheckEvd04
    | CheckEvd05
    | YearsValue Int
    | PercentValue Text
    | RowCount Int
    | Pair Text Text
    | AsOfNote Text
    | RangeNote Text Text
    | AtNote Text
    | PolicyNote Text
    | MatchDate Int
    | MatchReference Text
    | UnknownPeriod Text
    | BadReference Text
    | ReqCondition Text
    | ReqRule Text
    | ProbState Text
    | ProbStale Text
    | ProbSalesExceed Text Text
    | ProbTooLow Int Int
    | ProbScanUnknown Text
    | RetainUntil Text
    | RetentionExpired Text
    | ImportCounts Int Int Int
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
    SourceColumn -> cellSourceColumn locale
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
    CorrectionColumn -> cellCorrectionColumn locale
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
    BlueFiling -> cellBlueFiling locale
    WhiteFiling -> cellWhiteFiling locale
    IndividualType -> cellIndividualType locale
    CorporationType -> cellCorporationType locale
    TaxableStatus -> cellTaxableStatus locale
    ExemptStatus -> cellExemptStatus locale
    NotRegisteredInvoice -> cellNotRegisteredInvoice locale
    GeneralMethod -> cellGeneralMethod locale
    SimplifiedMethod -> cellSimplifiedMethod locale
    TwoTenthsMethod -> cellTwoTenthsMethod locale
    ThreeTenthsMethod -> cellThreeTenthsMethod locale
    MethodUndecided -> cellMethodUndecided locale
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
    RetentionNote -> cellRetentionNote locale
    ObservationNote -> cellObservationNote locale
    DivergedNote -> cellDivergedNote locale
    SignNote -> cellSignNote locale
    ProvisionalNote -> cellProvisionalNote locale
    DraftsIncludedNote -> cellDraftsIncludedNote locale
    ClosingReady -> cellClosingReady locale
    ClosingBlocked -> cellClosingBlocked locale
    ClosingAcknowledge -> cellClosingAcknowledge locale
    NoClosingPeriod -> cellNoClosingPeriod locale
    WrongKind -> cellWrongKind locale
    BadReportRange -> cellBadReportRange locale
    KnownNote -> cellKnownNote locale
    RequirementsHeading -> cellRequirementsHeading locale
    SatisfiedFinding -> cellSatisfiedFinding locale
    UnsatisfiedFinding -> cellUnsatisfiedFinding locale
    UndeterminedFinding -> cellUndeterminedFinding locale
    LinesHeading -> cellLinesHeading locale
    FiguresHeading -> cellFiguresHeading locale
    RowsHeading -> cellRowsHeading locale
    EstimatesHeading -> cellEstimatesHeading locale
    LocationsHeading -> cellLocationsHeading locale
    UnresolvedStatus -> cellUnresolvedStatus locale
    DuplicateStatus -> cellDuplicateStatus locale
    IdentifiedStatus -> cellIdentifiedStatus locale
    IgnoredStatus -> cellIgnoredStatus locale
    DeadlineRuleValue -> cellDeadlineRuleValue locale
    AllocationOrderValue -> cellAllocationOrderValue locale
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
    CheckInt01 -> cellCheckInt01 locale
    CheckInt02 -> cellCheckInt02 locale
    CheckInt03 -> cellCheckInt03 locale
    CheckInt04 -> cellCheckInt04 locale
    CheckInt06 -> cellCheckInt06 locale
    CheckInt07 -> cellCheckInt07 locale
    CheckInt08 -> cellCheckInt08 locale
    CheckJnl01 -> cellCheckJnl01 locale
    CheckObs01 -> cellCheckObs01 locale
    CheckObs02 -> cellCheckObs02 locale
    CheckEvt01 -> cellCheckEvt01 locale
    CheckDec01 -> cellCheckDec01 locale
    CheckDec02 -> cellCheckDec02 locale
    CheckRec01 -> cellCheckRec01 locale
    CheckRec02 -> cellCheckRec02 locale
    CheckRec03 -> cellCheckRec03 locale
    CheckRec04 -> cellCheckRec04 locale
    CheckAst01 -> cellCheckAst01 locale
    CheckPol01 -> cellCheckPol01 locale
    CheckOpn01 -> cellCheckOpn01 locale
    CheckChg01 -> cellCheckChg01 locale
    CheckChg02 -> cellCheckChg02 locale
    CheckMst01 -> cellCheckMst01 locale
    CheckMst02 -> cellCheckMst02 locale
    CheckMst03 -> cellCheckMst03 locale
    CheckEvd01 -> cellCheckEvd01 locale
    CheckEvd02 -> cellCheckEvd02 locale
    CheckEvd03 -> cellCheckEvd03 locale
    CheckEvd04 -> cellCheckEvd04 locale
    CheckEvd05 -> cellCheckEvd05 locale
    YearsValue years' -> cellYearsValue locale years'
    PercentValue rate' -> cellPercentValue locale rate'
    RowCount count' -> cellRowCount locale count'
    Pair label' value' -> cellPair locale label' value'
    AsOfNote date' -> cellAsOfNote locale date'
    RangeNote from' to' -> cellRangeNote locale from' to'
    AtNote reference' -> cellAtNote locale reference'
    PolicyNote policies' -> cellPolicyNote locale policies'
    MatchDate days' -> cellMatchDate locale days'
    MatchReference reference' -> cellMatchReference locale reference'
    UnknownPeriod period' -> cellUnknownPeriod locale period'
    BadReference reference' -> cellBadReference locale reference'
    ReqCondition condition' -> cellReqCondition locale condition'
    ReqRule rule' -> cellReqRule locale rule'
    ProbState state' -> cellProbState locale state'
    ProbStale at' -> cellProbStale locale at'
    ProbSalesExceed actual' limit' -> cellProbSalesExceed locale actual' limit'
    ProbTooLow actual' limit' -> cellProbTooLow locale actual' limit'
    ProbScanUnknown item' -> cellProbScanUnknown locale item'
    RetainUntil until' -> cellRetainUntil locale until'
    RetentionExpired until' -> cellRetentionExpired locale until'
    ImportCounts new' read' rejected' -> cellImportCounts locale new' read' rejected'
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


-- | 帳簿の検証の名前（設計書 10.5）。知らない検証なら 'Nothing'。
checkName :: Text -> Maybe ListingText
checkName = (`lookup` names)
    where
        names =
            [ ("CHK-INT-01", CheckInt01)
            , ("CHK-INT-02", CheckInt02)
            , ("CHK-INT-03", CheckInt03)
            , ("CHK-INT-04", CheckInt04)
            , ("CHK-INT-06", CheckInt06)
            , ("CHK-INT-07", CheckInt07)
            , ("CHK-INT-08", CheckInt08)
            , ("CHK-JNL-01", CheckJnl01)
            , ("CHK-OBS-01", CheckObs01)
            , ("CHK-OBS-02", CheckObs02)
            , ("CHK-EVT-01", CheckEvt01)
            , ("CHK-DEC-01", CheckDec01)
            , ("CHK-DEC-02", CheckDec02)
            , ("CHK-REC-01", CheckRec01)
            , ("CHK-REC-02", CheckRec02)
            , ("CHK-REC-03", CheckRec03)
            , ("CHK-REC-04", CheckRec04)
            , ("CHK-AST-01", CheckAst01)
            , ("CHK-POL-01", CheckPol01)
            , ("CHK-OPN-01", CheckOpn01)
            , ("CHK-CHG-01", CheckChg01)
            , ("CHK-CHG-02", CheckChg02)
            , ("CHK-MST-01", CheckMst01)
            , ("CHK-MST-02", CheckMst02)
            , ("CHK-MST-03", CheckMst03)
            , ("CHK-EVD-01", CheckEvd01)
            , ("CHK-EVD-02", CheckEvd02)
            , ("CHK-EVD-03", CheckEvd03)
            , ("CHK-EVD-04", CheckEvd04)
            , ("CHK-EVD-05", CheckEvd05)
            ]


-- | 未確定の事項を確定する次のコマンド（言語に依存しない）。
reviewCommand :: ReviewReason -> Text -> Text
reviewCommand reason shown = case reason of
    DraftFactReason -> "owl event confirm " <> shown
    ProposedDecisionReason -> "owl decide confirm " <> shown
    ProposedAssessmentReason -> "owl assess confirm " <> shown
    StaleDecisionReason -> "owl show " <> shown
    StaleAssessmentReason -> "owl show " <> shown
    DraftJournalReason -> "owl post " <> shown
