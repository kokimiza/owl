{- | 読み取りモデル：外部形式への出力（設計書 10.4、FR-EXP-001〜006・FR-INT-003）。

仕訳・確定報告・追跡情報・帳簿全体の現在状態を、符号化前の構造化された値として返す。
CSV・JSON・テキストへの符号化とファイルへの書込は基盤層（'Infrastructure.ExportFile'）が担い、
利用者への文言（平文であること、正本でないこと、欠落の明示）は
プレゼンテーション層がカタログから引く。金額は最小通貨単位の 10 進文字列で表し、
浮動小数点数にも、精度を失う JSON 数値にもしない（DEC-004）。

識別子は短縮形式でなく正式な UUID で出す（外部で突き合わせられるように）。
証憑の原本と所在はどの出力にも含めず、欠落として明示する。
-}
module Query.Export
    ( ExportFormat (..)
    , ExportScope (..)
    , emptyExportScope
    , ExportOmission (..)
    , omissionCode
    , ExportValue (..)
    , ExportTable (..)
    , ExportDocument (..)
    , ExportError (..)
    , journalExport
    , reportExport
    , traceExport
    , allExport
    )
where

import Data.Foldable (toList)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Book
    ( BookState
    , bookChart
    , bookCounterparties
    , bookDecisions
    , bookEvidence
    , bookIdentity
    , bookLedger
    , bookOffices
    , bookReports
    )
import Domain.Book.Account
    ( Account
    , AccountId
    , Side (..)
    , SubaccountId
    , accountId
    , accountType
    , code
    , contra
    , findAccount
    , findAllAccounts
    , findSubaccount
    , name
    , openItem
    , parent
    , postable
    , reconcilable
    , status
    , subaccountCode
    , subaccountId
    , subaccountName
    , subaccountRequirement
    , subaccountStatus
    , subaccountsOf
    )
import Domain.Book.Settings
    ( BookInput (..)
    , Entity (..)
    , bookContents
    , bookId
    )
import Domain.Counterparty
    ( CounterpartyId
    , CounterpartyInput (..)
    , counterpartyContent
    , counterpartyId
    , counterpartyStatus
    , findAllCounterparties
    , findCounterparty
    , registrationNumberText
    )
import Domain.Decision
    ( AccountingDecision
    , DecisionId
    , DecisionInput (..)
    , DecisionKind (..)
    , DecisionStatus
    , decisionBasedOn
    , decisionId
    , decisionInput
    , decisionPolicy
    , decisionReason
    , decisionStatus
    , findDecision
    )
import Domain.Evidence
    ( DocumentFields (..)
    , DocumentKind (..)
    , Evidence
    , FieldReading (..)
    , LinkStatus (..)
    , artifactId
    , artifactMediaType
    , artifactOriginalName
    , artifactSize
    , contentHash
    , evidenceCounterparty
    , evidenceId
    , evidenceKind
    , evidenceStatus
    , findAllEvidence
    , findAllLinks
    , linkStatus
    , linkSubject
    , linkedEvidence
    , originalArtifact
    , readField
    )
import Domain.Ledger.Journal
    ( EntryId
    , EntryKind (..)
    , EntryStatus (..)
    , JournalEntry
    , JournalLine
    , Origin (..)
    , PostingKey (..)
    , accountingDate
    , description
    , entryId
    , entryKind
    , entryStatus
    , findDraftEntries
    , findPostedEntries
    , journalLines
    , lineAccount
    , lineAmount
    , lineCounterparty
    , lineDueDate
    , lineMemo
    , lineNo
    , lineResource
    , lineSide
    , lineSubaccount
    , origin
    , postingKey
    , reversedBy
    )
import Domain.Office
    ( OfficeInput (..)
    , closedOn
    , findAllOffices
    , isPrimary
    , officeContent
    , officeId
    )
import Domain.Policy (Treatment (..))
import Domain.Reporting
    ( Figure
    , FinalizedReport
    , ReportBasis (..)
    , ReportId
    , ReportKind (..)
    , ReportRange (..)
    , ReportSpec (..)
    , ReportStatus (..)
    , allReports
    , approvedOn
    , figureAccount
    , figureAmount
    , figureChildren
    , figureContributions
    , figureCredit
    , figureDebit
    , figureEffects
    , figureKey
    , figureLabel
    , finalizedDigest
    , finalizedEdition
    , finalizedId
    , finalizedSpec
    , finalizedStatement
    , findReport
    , issuances
    , reportNotes
    , reportTitle
    , statementCurrency
    , statementFigures
    , statementLimitations
    , statementPolicies
    , statementStatus
    )
import Domain.Shared.DateRange (rangeEnd, rangeStart)
import Domain.Shared.Digest (digestAlgorithm, digestHex)
import Domain.Shared.Id (Id (..), Kind (..), LineId (..), displayId, displayPolicyRef)
import Domain.Shared.Money (Money (..), currency, minor, toMoney)
import Domain.Shared.Reason (reasonToText)
import Domain.Shared.Ref (EntityRef (..), displayRef)
import Query.Traceability
    ( Edge (..)
    , FigureRef (..)
    , Gap (..)
    , NodeKind (..)
    , NodeRef (..)
    , NodeStatus (..)
    , NodeSummary (..)
    , RelationKind (..)
    , TraceProjection
    , TxRef (..)
    , projectionEdges
    , projectionNodes
    )

import Domain.Book.Account qualified as Account
import Domain.Counterparty qualified as Counterparty
import Domain.Decision qualified as Decision
import Domain.Evidence qualified as Evidence
import Domain.Office qualified as Office


data ExportFormat = ExportCsv | ExportJson | ExportText
    deriving stock (Eq, Show)


-- | 出力範囲（FR-EXP-005）。日付は会計日で、両端を含む。科目はその子孫も含む。
data ExportScope = ExportScope {
    scopeFrom :: Maybe Day
    , scopeTo :: Maybe Day
    , scopeAccount :: Maybe AccountId
    , scopeCounterparty :: Maybe CounterpartyId
    }
    deriving stock (Eq, Show)


emptyExportScope :: ExportScope
emptyExportScope = ExportScope Nothing Nothing Nothing Nothing


-- | 外部形式の制約で出力されない情報（FR-EXP-006）。符号は言語によらない。
data ExportOmission
    = OmissionDecisionRationale
    | OmissionRelations
    | OmissionEvidenceOriginals
    | OmissionFigureContributions
    | OmissionOtherAggregates
    | OmissionRecordDetails
    deriving stock (Eq, Show)


omissionCode :: ExportOmission -> Text
omissionCode = \case
    OmissionDecisionRationale -> "decision-rationale"
    OmissionRelations -> "relations"
    OmissionEvidenceOriginals -> "evidence-originals"
    OmissionFigureContributions -> "figure-contributions"
    OmissionOtherAggregates -> "other-aggregates"
    OmissionRecordDetails -> "record-details"


-- | 符号化前の値。金額は 'ValueText' の 10 進文字列、件数と明細番号だけが整数。
data ExportValue
    = ValueText Text
    | ValueInteger Integer
    | ValueBool Bool
    | ValueNull
    | ValueList [ExportValue]
    | ValueObject [(Text, ExportValue)]
    deriving stock (Eq, Show)


data ExportTable = ExportTable {
    tableColumns :: [Text]
    , tableRows :: [[ExportValue]]
    }
    deriving stock (Eq, Show)


data ExportDocument = ExportDocument {
    documentKind :: Text
    , documentFormat :: ExportFormat
    , documentTable :: Maybe ExportTable
    , documentJson :: Maybe ExportValue
    , documentText :: Maybe Text
    , documentRows :: Int
    , documentOmissions :: [ExportOmission]
    }
    deriving stock (Eq, Show)


data ExportError
    = UnsupportedExportFormat ExportFormat
    | NoFinalizedReport
    | UnknownExportReport ReportId
    | ReportNotInScope ReportId
    | UnknownExportAccount AccountId
    | UnknownExportCounterparty CounterpartyId
    | UnknownExportSubaccount SubaccountId
    deriving stock (Eq, Show)


-- 値の組み立て ---------------------------------------------------------------

text :: Text -> ExportValue
text = ValueText


integer :: Integer -> ExportValue
integer = ValueInteger


maybeText :: Maybe Text -> ExportValue
maybeText = maybe ValueNull ValueText


idText :: Id k -> Text
idText (Id uuid) = UUID.toText uuid


dayText :: Day -> Text
dayText = T.show


maybeDay :: Maybe Day -> ExportValue
maybeDay = maybeText . fmap dayText


moneyMinor :: Money -> Text
moneyMinor = T.show . minor


currencyText :: Money -> Text
currencyText = T.show . currency


inRange :: ExportScope -> Day -> Bool
inRange scope day =
    all (<= day) (scopeFrom scope) && all (day <=) (scopeTo scope)


scopeValue :: ExportScope -> ExportValue
scopeValue scope =
    ValueObject
        [ ("from", maybeDay (scopeFrom scope))
        , ("to", maybeDay (scopeTo scope))
        , ("account_id", maybeText (idText <$> scopeAccount scope))
        , ("counterparty_id", maybeText (idText <$> scopeCounterparty scope))
        ]


-- | JSON の封筒（FR-INT-003：写しであり正本でないこと、暗号化されないこと）。
envelope :: Text -> ExportScope -> [ExportOmission] -> [(Text, ExportValue)] -> ExportValue
envelope kind scope omissions fields =
    ValueObject
        ( [ ("format", text "owl-export/1")
          , ("kind", text kind)
          , ("copy_not_original", ValueBool True)
          , ("encrypted", ValueBool False)
          , ("scope", scopeValue scope)
          , ("omissions", ValueList (map (text . omissionCode) omissions))
          ]
            <> fields
        )


-- | 表のセル：入れ子は @;@ でつなぎ、欠けた値は空にする（CSV の列は固定）。
cellOf :: ExportValue -> ExportValue
cellOf = \case
    ValueList values -> ValueText (T.intercalate ";" (map cellText values))
    ValueObject _ -> ValueText ""
    ValueNull -> ValueText ""
    value -> value
    where
        cellText = \case
            ValueText value -> value
            ValueInteger value -> T.show value
            ValueBool value -> if value then "true" else "false"
            _ -> ""


tableOf :: [Text] -> [ExportValue] -> ExportTable
tableOf columns rows =
    ExportTable columns [[cellOf (fieldOf column row) | column <- columns] | row <- rows]
    where
        fieldOf column = \case
            ValueObject pairs -> fromMaybe ValueNull (lookup column pairs)
            _ -> ValueNull


-- | 科目とその子孫（科目フィルタは集計科目で絞れるようにする）。
accountWithDescendants :: BookState -> AccountId -> Set AccountId
accountWithDescendants state root = go (Set.singleton root) [root]
    where
        children =
            Map.fromListWith
                (<>)
                [ (p, [accountId account])
                | account <- findAllAccounts (bookChart state)
                , Just p <- [parent account]
                ]
        go seen [] = seen
        go seen (next : rest) =
            let
                fresh = [child | child <- Map.findWithDefault [] next children, Set.notMember child seen]
            in
                go (foldr Set.insert seen fresh) (rest <> fresh)


-- 仕訳（FR-EXP-002） ---------------------------------------------------------

journalColumns :: [Text]
journalColumns =
    [ "journal_id"
    , "line_no"
    , "accounting_date"
    , "entry_status"
    , "entry_kind"
    , "account_id"
    , "account_code"
    , "account_name"
    , "subaccount_id"
    , "subaccount_code"
    , "subaccount_name"
    , "side"
    , "amount_minor"
    , "currency"
    , "description"
    , "counterparty_id"
    , "counterparty_name"
    , "due_date"
    , "memo"
    , "resource_id"
    , "origin_kind"
    , "related_entry_id"
    , "reversed_by_id"
    , "decision_ids"
    , "fact_ids"
    , "evidence_ids"
    ]


journalExport :: ExportFormat -> ExportScope -> BookState -> Either ExportError ExportDocument
journalExport format scope state = case format of
    ExportText -> Left (UnsupportedExportFormat ExportText)
    _ -> do
        rows <- journalRows scope state
        let
            omissions = case format of
                ExportCsv -> [OmissionDecisionRationale, OmissionRelations, OmissionEvidenceOriginals]
                _ -> [OmissionRelations, OmissionEvidenceOriginals]
        pure
            ExportDocument {
                documentKind = "journal"
                , documentFormat = format
                , documentTable = case format of
                    ExportCsv -> Just (tableOf journalColumns rows)
                    _ -> Nothing
                , documentJson = case format of
                    ExportJson -> Just (envelope "journal" scope omissions [("rows", ValueList rows)])
                    _ -> Nothing
                , documentText = Nothing
                , documentRows = length rows
                , documentOmissions = omissions
                }


journalRows :: ExportScope -> BookState -> Either ExportError [ExportValue]
journalRows scope state =
    concat <$> traverse entryRows entries
    where
        entries =
            sortOn
                (\entry -> (accountingDate entry, entryId entry))
                [ entry
                | entry <- findPostedEntries (bookLedger state) <> findDraftEntries (bookLedger state)
                , inRange scope (accountingDate entry)
                ]
        accounts = case scopeAccount scope of
            Nothing -> Nothing
            Just root -> Just (accountWithDescendants state root)
        evidenceBySubject =
            Map.fromListWith
                (<>)
                [ (linkSubject link, [linkedEvidence link])
                | link <- findAllLinks (bookEvidence state)
                , linkStatus link == Linked
                ]
        entryRows entry =
            traverse
                (lineRow entry decisions facts)
                (filter wanted (journalLines entry))
            where
                decisions = originDecisions (origin entry)
                facts = originFacts state decisions
        wanted line =
            all (Set.member (lineAccount line)) accounts
                && all (== lineCounterparty line) (Just <$> scopeCounterparty scope)
        lineRow entry decisions facts line = do
            account <-
                maybe
                    (Left (UnknownExportAccount (lineAccount line)))
                    Right
                    (findAccount (lineAccount line) (bookChart state))
            subaccount <- case lineSubaccount line of
                Nothing -> Right Nothing
                Just subId ->
                    maybe
                        (Left (UnknownExportSubaccount subId))
                        (Right . Just)
                        (findSubaccount (lineAccount line) subId (bookChart state))
            counterparty <- case lineCounterparty line of
                Nothing -> Right Nothing
                Just counterpartyId' ->
                    maybe
                        (Left (UnknownExportCounterparty counterpartyId'))
                        (Right . Just)
                        (findCounterparty counterpartyId' (bookCounterparties state))
            let
                amount = toMoney (lineAmount line)
                evidence =
                    originEvidence evidenceBySubject entry line decisions facts
            pure
                ( ValueObject
                    [ ("journal_id", text (idText (entryId entry)))
                    , ("line_no", integer (fromIntegral (lineNo line)))
                    , ("accounting_date", text (dayText (accountingDate entry)))
                    , ("entry_status", text (entryStatusCode (entryStatus entry)))
                    , ("entry_kind", text (entryKindCode (entryKind entry)))
                    , ("account_id", text (idText (lineAccount line)))
                    , ("account_code", text (code account))
                    , ("account_name", text (name account))
                    , ("subaccount_id", maybeText (idText <$> lineSubaccount line))
                    , ("subaccount_code", maybeText (subaccountCode <$> subaccount))
                    , ("subaccount_name", maybeText (subaccountName <$> subaccount))
                    , ("side", text (sideCode (lineSide line)))
                    , ("amount_minor", text (moneyMinor amount))
                    , ("currency", text (currencyText amount))
                    , ("description", text (description entry))
                    , ("counterparty_id", maybeText (idText <$> lineCounterparty line))
                    ,
                        ( "counterparty_name"
                        , maybeText (counterpartyName . counterpartyContent <$> counterparty)
                        )
                    , ("due_date", maybeDay (lineDueDate line))
                    , ("memo", maybeText (lineMemo line))
                    , ("resource_id", maybeText (idText <$> lineResource line))
                    , ("origin_kind", text (originKindCode (origin entry)))
                    , ("related_entry_id", maybeText (idText <$> originRelated (origin entry)))
                    , ("reversed_by_id", maybeText (idText <$> reversedBy entry))
                    , ("posting_key", maybeText (postingKeyText <$> postingKey entry))
                    , ("decision_ids", ValueList (map (text . idText) decisions))
                    , ("fact_ids", ValueList (map (text . idText) facts))
                    , ("evidence_ids", ValueList (map (text . idText) evidence))
                    ,
                        ( "decisions"
                        , ValueList
                            ( mapMaybe
                                (\decision -> decisionValue <$> findDecision decision (bookDecisions state))
                                decisions
                            )
                        )
                    ]
                )
        postingKeyText (PostingKey key) = key


entryStatusCode :: EntryStatus -> Text
entryStatusCode = \case
    Draft -> "draft"
    Posted -> "posted"


entryKindCode :: EntryKind -> Text
entryKindCode = \case
    Regular -> "regular"
    Opening -> "opening"
    ClosingAdjustment -> "closing-adjustment"
    Reversal -> "reversal"


sideCode :: Side -> Text
sideCode = \case
    Debit -> "debit"
    Credit -> "credit"


originKindCode :: Origin -> Text
originKindCode = \case
    FromDecisions _ -> "decisions"
    Manual _ -> "manual"
    ReversalOf _ _ -> "reversal"
    CorrectionOf _ _ _ -> "correction"
    AdjustmentOf _ _ -> "adjustment"
    OpeningBalance -> "opening-balance"


originRelated :: Origin -> Maybe EntryId
originRelated = \case
    ReversalOf entry _ -> Just entry
    CorrectionOf entry _ _ -> Just entry
    AdjustmentOf entry _ -> Just entry
    _ -> Nothing


originDecisions :: Origin -> [DecisionId]
originDecisions = \case
    FromDecisions decisions -> toList decisions
    CorrectionOf _ _ decisions -> toList decisions
    AdjustmentOf _ decisions -> toList decisions
    _ -> []


-- | 判断の根拠の事実（判断が記録した版の対象と、対象に挙げた事実）。
originFacts :: BookState -> [DecisionId] -> [Id 'KFact]
originFacts state decisions =
    Set.toList . Set.fromList $
        concat
            [ Map.keys (decisionBasedOn decision)
                <> [fact | RefFact fact <- toList (inputSubjects (decisionInput decision))]
            | decisionId' <- decisions
            , Just decision <- [findDecision decisionId' (bookDecisions state)]
            ]


-- | 仕訳・明細・判断・事実に有効に関連付けられた証憑（原本は含めない）。
originEvidence
    :: Map EntityRef [Evidence.EvidenceId]
    -> JournalEntry
    -> JournalLine
    -> [DecisionId]
    -> [Id 'KFact]
    -> [Evidence.EvidenceId]
originEvidence evidenceBySubject entry line decisions facts =
    Set.toList . Set.fromList $
        concatMap
            (\subject -> Map.findWithDefault [] subject evidenceBySubject)
            subjects
    where
        subjects =
            [ RefJournal (entryId entry)
            , RefLine (LineId (entryId entry) (lineNo line))
            ]
                <> map RefDecision decisions
                <> map RefFact facts


decisionValue :: AccountingDecision -> ExportValue
decisionValue decision =
    ValueObject
        [ ("id", text (idText (decisionId decision)))
        , ("kind", text (decisionKindCode (inputKind input)))
        , ("treatment", text (treatmentCode (inputTreatment input)))
        , ("policy", maybeText (displayPolicyRef <$> decisionPolicy decision))
        , ("reason", text (reasonToText (decisionReason decision)))
        , ("decided_on", text (dayText (inputDecidedOn input)))
        , ("effective_on", text (dayText (inputEffectiveOn input)))
        , ("status", text (decisionStatusCode (decisionStatus decision)))
        ]
    where
        input = decisionInput decision


decisionKindCode :: DecisionKind -> Text
decisionKindCode = \case
    Recognition -> "recognition"
    NonRecognition -> "non-recognition"
    Measurement -> "measurement"
    Classification -> "classification"
    Estimate -> "estimate"
    Settlement -> "settlement"


treatmentCode :: Treatment -> Text
treatmentCode = \case
    OtherTreatment other -> "other:" <> other
    treatment -> T.toLower (T.pack (show treatment))


decisionStatusCode :: DecisionStatus -> Text
decisionStatusCode = \case
    Decision.Proposed -> "proposed"
    Decision.Confirmed -> "confirmed"
    Decision.Superseded _ _ -> "superseded"
    Decision.Withdrawn _ -> "withdrawn"


-- 財務情報（FR-EXP-003） -----------------------------------------------------

reportColumns :: [Text]
reportColumns =
    [ "report_id"
    , "report_title"
    , "report_kind"
    , "report_status"
    , "range_from"
    , "range_to"
    , "figure_key"
    , "parent_key"
    , "depth"
    , "label"
    , "account_id"
    , "account_code"
    , "amount_minor"
    , "debit_minor"
    , "credit_minor"
    , "currency"
    , "effect_decision_ids"
    ]


reportExport
    :: ExportFormat
    -> ExportScope
    -> Maybe ReportId
    -> BookState
    -> Either ExportError ExportDocument
reportExport format scope specified state = do
    reports <- selectedReports scope specified state
    let
        values = map (reportValue scope state) reports
        rows = concatMap figureRowsOf values
        omissions = case format of
            ExportJson -> []
            _ -> [OmissionFigureContributions]
    pure
        ExportDocument {
            documentKind = "report"
            , documentFormat = format
            , documentTable = case format of
                ExportCsv -> Just (tableOf reportColumns rows)
                _ -> Nothing
            , documentJson = case format of
                ExportJson ->
                    Just (envelope "report" scope omissions [("reports", ValueList values)])
                _ -> Nothing
            , documentText = case format of
                ExportText -> Just (reportText reports values)
                _ -> Nothing
            , documentRows = length rows
            , documentOmissions = omissions
            }
    where
        figureRowsOf = \case
            ValueObject pairs -> case lookup "figures" pairs of
                Just (ValueList figures) -> figures
                _ -> []
            _ -> []


selectedReports
    :: ExportScope -> Maybe ReportId -> BookState -> Either ExportError [FinalizedReport]
selectedReports scope specified state = case specified of
    Just reportId -> case findReport reportId (bookReports state) of
        Nothing -> Left (UnknownExportReport reportId)
        Just report
            | reportInRange scope report -> Right [report]
            | otherwise -> Left (ReportNotInScope reportId)
    Nothing ->
        case filter (reportInRange scope) (allReports (bookReports state)) of
            [] -> Left NoFinalizedReport
            reports -> Right reports


reportInRange :: ExportScope -> FinalizedReport -> Bool
reportInRange scope report = case reportRange (finalizedSpec report) of
    AsOfDay day -> inRange scope day
    During range ->
        all (<= rangeEnd range) (scopeFrom scope)
            && all (rangeStart range <=) (scopeTo scope)


reportKindCode :: ReportKind -> Text
reportKindCode = \case
    TrialBalance -> "trial-balance"
    BalanceSheet -> "balance-sheet"
    IncomeStatement -> "income-statement"


reportStatusCode :: ReportStatus -> Text
reportStatusCode = \case
    Final -> "final"
    Provisional -> "provisional"
    IncludesDrafts -> "includes-drafts"


reportValue :: ExportScope -> BookState -> FinalizedReport -> ExportValue
reportValue scope state report =
    ValueObject
        [ ("id", text (idText (finalizedId report)))
        , ("title", text (reportTitle edition))
        , ("notes", ValueList (map text (reportNotes edition)))
        , ("kind", text (reportKindCode (reportKind spec)))
        , ("status", text (reportStatusCode (statementStatus statement)))
        , ("basis", text (basisCode (reportBasis spec)))
        , ("range", rangeValue (reportRange spec))
        , ("at_tx", text (idText (reportAt spec)))
        , ("specification_version", integer (specificationVersion spec))
        , ("policies", ValueList (map (text . displayPolicyRef) (statementPolicies statement)))
        , ("limitations", ValueList (map text (statementLimitations statement)))
        , ("currency", text (T.show (statementCurrency statement)))
        , ("approved_on", maybeDay (approvedOn report))
        , ("issuances", integer (fromIntegral (length (issuances report))))
        ,
            ( "digest"
            , ValueObject
                [ ("algorithm", text (digestAlgorithm (finalizedDigest report)))
                , ("hex", text (digestHex (finalizedDigest report)))
                ]
            )
        , ("figures", ValueList figures)
        ]
    where
        spec = finalizedSpec report
        statement = finalizedStatement report
        edition = finalizedEdition report
        figures =
            concatMap
                (flattenFigure wantedAccounts state report Nothing 0)
                (statementFigures statement)
        wantedAccounts =
            accountWithDescendants state <$> scopeAccount scope
        basisCode = \case
            PostedOnly -> "posted-only"
            IncludingDrafts -> "including-drafts"
        rangeValue = \case
            AsOfDay day ->
                ValueObject [("as_of", text (dayText day))]
            During range ->
                ValueObject
                    [ ("from", text (dayText (rangeStart range)))
                    , ("to", text (dayText (rangeEnd range)))
                    ]


-- | 表示行を平らにし、科目フィルタでは一致する行とその祖先だけを残す。
flattenFigure
    :: Maybe (Set AccountId)
    -> BookState
    -> FinalizedReport
    -> Maybe Text
    -> Int
    -> Figure
    -> [ExportValue]
flattenFigure wantedAccounts state report parentKey depth figure
    | not wanted = []
    | otherwise = row : children
    where
        children =
            concatMap
                (flattenFigure wantedAccounts state report (Just (figureKey figure)) (depth + 1))
                (figureChildren figure)
        wanted = case wantedAccounts of
            Nothing -> True
            Just accounts ->
                maybe False (`Set.member` accounts) (figureAccount figure)
                    || not (null children)
        (rangeFrom, rangeTo) = case reportRange (finalizedSpec report) of
            AsOfDay day -> (day, day)
            During range -> (rangeStart range, rangeEnd range)
        account = figureAccount figure >>= \accountId' -> findAccount accountId' (bookChart state)
        row =
            ValueObject
                [ ("report_id", text (idText (finalizedId report)))
                , ("report_title", text (reportTitle (finalizedEdition report)))
                , ("report_kind", text (reportKindCode (reportKind (finalizedSpec report))))
                ,
                    ( "report_status"
                    , text (reportStatusCode (statementStatus (finalizedStatement report)))
                    )
                , ("range_from", text (dayText rangeFrom))
                , ("range_to", text (dayText rangeTo))
                , ("figure_key", text (figureKey figure))
                , ("parent_key", maybeText parentKey)
                , ("depth", integer (fromIntegral depth))
                , ("label", text (figureLabel figure))
                , ("account_id", maybeText (idText <$> figureAccount figure))
                , ("account_code", maybeText (code <$> account))
                , ("amount_minor", text (moneyMinor (figureAmount figure)))
                , ("debit_minor", text (moneyMinor (figureDebit figure)))
                , ("credit_minor", text (moneyMinor (figureCredit figure)))
                , ("currency", text (currencyText (figureAmount figure)))
                ,
                    ( "contribution_line_ids"
                    , ValueList
                        [ text (idText entry <> "/" <> T.show line)
                        | (LineId entry line, _) <- figureContributions figure
                        ]
                    )
                ,
                    ( "effect_decision_ids"
                    , ValueList (map (text . idText . fst) (figureEffects figure))
                    )
                ]


-- | テキスト形式：ヘッダ（範囲・状態・方針・制約）と表示行（設計書 10.4）。
reportText :: [FinalizedReport] -> [ExportValue] -> Text
reportText reports values =
    T.unlines (concat (zipWith one reports values))
    where
        one report value =
            [ "report: " <> idText (finalizedId report)
            , "title: " <> oneLine (reportTitle (finalizedEdition report))
            , "kind: " <> reportKindCode (reportKind (finalizedSpec report))
            , "status: " <> reportStatusCode (statementStatus (finalizedStatement report))
            , "range: " <> rangeText (reportRange (finalizedSpec report))
            , ( "policies: "
                    <> T.intercalate
                        ", "
                        (map displayPolicyRef (statementPolicies (finalizedStatement report)))
              )
            , "limitations:"
            ]
                <> map
                    (("  - " <>) . oneLine)
                    (statementLimitations (finalizedStatement report))
                <> map figureLine (figuresOf value)
                <> [""]
        figuresOf = \case
            ValueObject pairs -> case lookup "figures" pairs of
                Just (ValueList figures) -> figures
                _ -> []
            _ -> []
        figureLine figure =
            T.replicate (2 * depthOf figure) " "
                <> oneLine (fieldText "label" figure)
                <> " "
                <> fieldText "amount_minor" figure
                <> " "
                <> fieldText "currency" figure
                <> " (debit "
                <> fieldText "debit_minor" figure
                <> ", credit "
                <> fieldText "credit_minor" figure
                <> ")"
        depthOf figure = case fieldOf "depth" figure of
            Just (ValueInteger depth) -> fromIntegral depth
            _ -> 0
        fieldOf key = \case
            ValueObject pairs -> lookup key pairs
            _ -> Nothing
        fieldText key figure = case fieldOf key figure of
            Just (ValueText value) -> value
            _ -> ""
        rangeText = \case
            AsOfDay day -> dayText day
            During range -> dayText (rangeStart range) <> ".." <> dayText (rangeEnd range)
        oneLine = T.unwords . T.words


-- 追跡情報（FR-EXP-004） -----------------------------------------------------

traceExport :: ExportScope -> Maybe NodeRef -> TraceProjection -> ExportDocument
traceExport scope start projection =
    ExportDocument {
        documentKind = "trace"
        , documentFormat = ExportJson
        , documentTable = Nothing
        , documentJson =
            Just
                ( envelope
                    "trace"
                    scope
                    omissions
                    [("nodes", ValueList nodes), ("edges", ValueList edges)]
                )
        , documentText = Nothing
        , documentRows = length nodes + length edges
        , documentOmissions = omissions
        }
    where
        omissions = [OmissionEvidenceOriginals, OmissionRecordDetails]
        (nodes, edges) = traceValues scope start projection


traceValues :: ExportScope -> Maybe NodeRef -> TraceProjection -> ([ExportValue], [ExportValue])
traceValues scope start projection = (map nodeValue keptNodes, map edgeValue keptEdges)
    where
        allNodes = Map.elems (projectionNodes projection)
        allEdges = projectionEdges projection
        reachable = case start of
            Nothing -> Set.fromList (map summaryRef allNodes)
            Just root -> reachableFrom root allEdges
        rangedEdges =
            [ edge
            | edge <- allEdges
            , edgeFrom edge `Set.member` reachable
            , edgeTo edge `Set.member` reachable
            , rangeWanted (edgeEffectiveOn edge)
            ]
        rangeWanted = case (scopeFrom scope, scopeTo scope) of
            (Nothing, Nothing) -> const True
            _ -> maybe False (inRange scope)
        keptEdges = rangedEdges
        endpoints =
            Set.fromList (concatMap (\edge -> [edgeFrom edge, edgeTo edge]) keptEdges)
        keptNodes =
            [ summary
            | summary <- allNodes
            , summaryRef summary `Set.member` reachable
            , case (scopeFrom scope, scopeTo scope) of
                (Nothing, Nothing) -> True
                _ ->
                    summaryRef summary `Set.member` endpoints
                        || maybe False (inRange scope) (summaryDate summary)
            ]


reachableFrom :: NodeRef -> [Edge] -> Set NodeRef
reachableFrom root edges = go (Set.singleton root) [root]
    where
        neighbours =
            Map.fromListWith
                (<>)
                (concatMap (\edge -> [(edgeFrom edge, [edgeTo edge]), (edgeTo edge, [edgeFrom edge])]) edges)
        go seen [] = seen
        go seen (next : rest) =
            let
                fresh =
                    [ neighbour
                    | neighbour <- Map.findWithDefault [] next neighbours
                    , Set.notMember neighbour seen
                    ]
            in
                go (foldr Set.insert seen fresh) (rest <> fresh)


nodeRefId :: NodeRef -> Text
nodeRefId = \case
    FigureNode (FigureRef report key) -> idText report <> ":" <> key
    EntityNode ref -> case ref of
        RefEvidence i -> idText i
        RefObservation i -> idText i
        RefFact i -> idText i
        RefPolicy policy -> displayPolicyRef policy
        RefAssessment i -> idText i
        RefDecision i -> idText i
        RefJournal i -> idText i
        RefLine (LineId entry line) -> idText entry <> "/" <> T.show line
        RefClearing i -> idText i
        RefReconciliation i -> idText i
        RefResource i -> idText i
        RefImport i -> idText i
        RefAccount i -> idText i
        RefClose i -> idText i
        RefReport i -> idText i
        RefOffice i -> idText i
        RefCounterparty i -> idText i
        RefSubaccount i -> idText i


nodeRefDisplay :: NodeRef -> Text
nodeRefDisplay = \case
    FigureNode (FigureRef report key) -> displayId report <> ":" <> key
    EntityNode ref -> displayRef ref


nodeKindCode :: NodeKind -> Text
nodeKindCode = \case
    EvidenceNode -> "evidence"
    ObservationNode -> "observation"
    FactNode -> "fact"
    PolicyNode -> "policy"
    AssessmentNode -> "assessment"
    DecisionNode -> "decision"
    JournalNode -> "journal"
    LineNode -> "line"
    ClearingNode -> "clearing"
    ReconciliationNode -> "reconciliation"
    ResourceNode -> "resource"
    ImportNode -> "import"
    AccountNode -> "account"
    CloseNode -> "close"
    ReportNode -> "report"
    FigureNodeKind -> "figure"
    OfficeNode -> "office"
    CounterpartyNode -> "counterparty"
    SubaccountNode -> "subaccount"


relationCode :: RelationKind -> Text
relationCode = \case
    EvidencedBy -> "evidenced-by"
    ObservedFrom -> "observed-from"
    Identifies -> "identifies"
    DuplicateOf -> "duplicate-of"
    DerivedFrom -> "derived-from"
    Recognizes -> "recognizes"
    Measures -> "measures"
    Settles -> "settles"
    Returns -> "returns"
    Refunds -> "refunds"
    RelatedTo -> "related-to"
    Modifies -> "modifies"
    Allocates -> "allocates"
    Clears -> "clears"
    ReconcilesWith -> "reconciles-with"
    Reverses -> "reverses"
    Corrects -> "corrects"
    Supersedes -> "supersedes"
    ContributesTo -> "contributes-to"
    AppliesPolicy -> "applies-policy"
    BelongsTo -> "belongs-to"
    PostsTo -> "posts-to"


nodeValue :: NodeSummary -> ExportValue
nodeValue summary =
    ValueObject
        [ ("id", text (nodeRefId (summaryRef summary)))
        , ("display_id", text (nodeRefDisplay (summaryRef summary)))
        , ("kind", text (nodeKindCode (summaryKind summary)))
        , ("label", text (summaryLabel summary))
        , ("amount_minor", maybeText (moneyMinor <$> summaryAmount summary))
        , ("currency", maybeText (currencyText <$> summaryAmount summary))
        , ("date", maybeDay (summaryDate summary))
        , ("status", nodeStatusValue (summaryStatus summary))
        , ("recorded_tx", maybeText (idText . txRefId <$> summaryRecordedIn summary))
        , ("gaps", ValueList (map gapValue (summaryGaps summary)))
        ]


nodeStatusValue :: NodeStatus -> ExportValue
nodeStatusValue = \case
    NodeActive -> status "active" []
    NodeDraft -> status "draft" []
    NodePosted -> status "posted" []
    NodeCancelled reason -> status "cancelled" [("reason", text (reasonToText reason))]
    NodeSuperseded by reason ->
        status
            "superseded"
            [ ("superseded_by", text (nodeRefId by))
            , ("reason", maybeText (reasonToText <$> reason))
            ]
    NodeWithdrawn reason -> status "withdrawn" [("reason", text (reasonToText reason))]
    NodeRetracted reason -> status "retracted" [("reason", text (reasonToText reason))]
    NodeReopened reason -> status "reopened" [("reason", text (reasonToText reason))]
    NodeInactive reason -> status "inactive" [("reason", text (reasonToText reason))]
    NodeMissing -> status "missing" []
    where
        status code' fields = ValueObject (("code", text code') : fields)


gapValue :: Gap -> ExportValue
gapValue = \case
    NoDecision -> gap "no-decision" []
    NoFact -> gap "no-fact" []
    NoPolicy -> gap "no-policy" []
    NoCalculation -> gap "no-calculation" []
    EvidenceMissing -> gap "evidence-missing" []
    EvidenceWaived kind reason ->
        gap
            "evidence-waived"
            [ ("waiver_kind", text (T.pack (show kind)))
            , ("reason", text (reasonToText reason))
            ]
    EvidenceFileMissing -> gap "evidence-file-missing" []
    EvidenceFileAltered -> gap "evidence-file-altered" []
    EvidenceNotChecked -> gap "evidence-not-checked" []
    DanglingReferenceGap ref -> gap "dangling-reference" [("reference", text (nodeRefId ref))]
    TxUnknown -> gap "tx-unknown" []
    UnexplainedAmount amount ->
        gap
            "unexplained-amount"
            [ ("amount_minor", text (moneyMinor amount))
            , ("currency", text (currencyText amount))
            ]
    where
        gap code' fields = ValueObject (("code", text code') : fields)


edgeValue :: Edge -> ExportValue
edgeValue edge =
    ValueObject
        [ ("relation", text (relationCode (edgeRelation edge)))
        , ("from", text (nodeRefId (edgeFrom edge)))
        , ("to", text (nodeRefId (edgeTo edge)))
        , ("amount_minor", maybeText (moneyMinor <$> edgeAmount edge))
        , ("currency", maybeText (currencyText <$> edgeAmount edge))
        , ("effective_on", maybeDay (edgeEffectiveOn edge))
        , ("reason", maybeText (reasonToText <$> edgeReason edge))
        , ("recorded_tx", maybeText (idText . txRefId <$> edgeRecordedIn edge))
        , ("ended_tx", maybeText (idText . txRefId <$> edgeEndedIn edge))
        , ("ended_reason", maybeText (reasonToText <$> edgeEndedReason edge))
        , ("active", ValueBool (edgeActive edge))
        ]


-- 帳簿全体（FR-EXP-001） -----------------------------------------------------

allExport :: ExportScope -> BookState -> TraceProjection -> Either ExportError ExportDocument
allExport scope state projection = do
    journal <- journalRows scope state
    let
        reports =
            map
                (reportValue scope state)
                (filter (reportInRange scope) (allReports (bookReports state)))
        (nodes, edges) = traceValues scope Nothing projection
        omissions = [OmissionEvidenceOriginals, OmissionOtherAggregates, OmissionRecordDetails]
    pure
        ExportDocument {
            documentKind = "all"
            , documentFormat = ExportJson
            , documentTable = Nothing
            , documentJson =
                Just
                    ( envelope
                        "all"
                        scope
                        omissions
                        [ ("book", bookValue state)
                        , ("journal", ValueList journal)
                        , ("accounts", ValueList (map accountValue accounts))
                        , ("counterparties", ValueList (map counterpartyValue counterparties))
                        , ("offices", ValueList (map officeValue offices))
                        , ("reports", ValueList reports)
                        , ("evidence", ValueList (map evidenceValue evidence))
                        ,
                            ( "trace"
                            , ValueObject
                                [("nodes", ValueList nodes), ("edges", ValueList edges)]
                            )
                        ]
                    )
            , documentText = Nothing
            , documentRows = length journal
            , documentOmissions = omissions
            }
    where
        accounts = sortOn code (findAllAccounts (bookChart state))
        counterparties = findAllCounterparties (bookCounterparties state)
        offices = findAllOffices (bookOffices state)
        evidence = findAllEvidence (bookEvidence state)


bookValue :: BookState -> ExportValue
bookValue state = case bookIdentity state of
    Nothing -> ValueNull
    Just book ->
        let
            contents = bookContents book
            Entity entityName entityKind = accountingEntity contents
        in
            ValueObject
                [ ("id", text (idText (bookId book)))
                , ("name", text (bookName contents))
                , ("entity_name", text entityName)
                , ("entity_kind", text (T.pack (show entityKind)))
                , ("currency", text (T.show (functionalCurrency contents)))
                , ("time_zone", text (displayTimeZone contents))
                ]


accountValue :: Account -> ExportValue
accountValue account =
    ValueObject
        [ ("id", text (idText (accountId account)))
        , ("code", text (code account))
        , ("name", text (name account))
        , ("type", text (T.toLower (T.pack (show (accountType account)))))
        , ("parent_id", maybeText (idText <$> parent account))
        , ("postable", ValueBool (postable account))
        , ("contra", ValueBool (contra account))
        , ("open_item", ValueBool (openItem account))
        , ("reconcilable", ValueBool (reconcilable account))
        , ("status", text (accountStatusCode (status account)))
        , ("subaccount_requirement", text (T.toLower (T.pack (show (subaccountRequirement account)))))
        ,
            ( "subaccounts"
            , ValueList
                [ ValueObject
                    [ ("id", text (idText (subaccountId sub)))
                    , ("code", text (subaccountCode sub))
                    , ("name", text (subaccountName sub))
                    , ("status", text (accountStatusCode (subaccountStatus sub)))
                    ]
                | sub <- Map.elems (subaccountsOf account)
                ]
            )
        ]
    where
        accountStatusCode = \case
            Account.Active -> "active"
            Account.Inactive _ -> "inactive"


counterpartyValue :: Counterparty.Counterparty -> ExportValue
counterpartyValue counterparty =
    ValueObject
        [ ("id", text (idText (counterpartyId counterparty)))
        , ("name", text (counterpartyName contents))
        , ("kana", maybeText (counterpartyKana contents))
        ,
            ( "registration_number"
            , maybeText (registrationNumberText <$> counterpartyRegistration contents)
            )
        ,
            ( "roles"
            , ValueList
                (map (text . T.toLower . T.pack . show) (toList (counterpartyRoles contents)))
            )
        , ("status", text statusCode)
        ]
    where
        contents = counterpartyContent counterparty
        statusCode = case counterpartyStatus counterparty of
            Counterparty.Active -> "active"
            Counterparty.Inactive _ -> "inactive"


officeValue :: Office.Office -> ExportValue
officeValue office =
    ValueObject
        [ ("id", text (idText (officeId office)))
        , ("name", text (officeName (officeContent office)))
        , ("opened_on", text (dayText (openedOn (officeContent office))))
        , ("closed_on", maybeDay (closedOn office))
        , ("primary", ValueBool (isPrimary office))
        ]


-- | 証憑のメタデータだけ。原本・所在・取得元は出さない。
evidenceValue :: Evidence -> ExportValue
evidenceValue evidence =
    ValueObject
        [ ("id", text (idText (evidenceId evidence)))
        , ("kind", text (documentKindCode (evidenceKind evidence)))
        , ("status", text statusCode)
        , ("counterparty_id", maybeText (idText <$> evidenceCounterparty evidence))
        , ("artifact_id", text (idText (artifactId artifact)))
        , ("original_name", text (artifactOriginalName artifact))
        , ("media_type", text (artifactMediaType artifact))
        , ("size_bytes", integer (artifactSize artifact))
        ,
            ( "hash"
            , ValueObject
                [ ("algorithm", text (digestAlgorithm (contentHash evidence)))
                , ("hex", text (digestHex (contentHash evidence)))
                ]
            )
        , ("transaction_date", readingValue dayText (readField dfTransactionDate evidence))
        ,
            ( "amount_minor"
            , readingValue moneyMinor (readField dfAmount evidence)
            )
        ,
            ( "counterparty_name"
            , readingValue id (readField dfCounterpartyName evidence)
            )
        ]
    where
        artifact = originalArtifact evidence
        statusCode = case evidenceStatus evidence of
            Evidence.Current -> "current"
            Evidence.Superseded _ _ -> "superseded"
            Evidence.Withdrawn _ -> "withdrawn"
        readingValue render = \case
            ConfirmedValue value ->
                ValueObject
                    [("value", text (render value)), ("confirmation", text "confirmed")]
            UnconfirmedValue value ->
                ValueObject
                    [("value", text (render value)), ("confirmation", text "unconfirmed")]
            NotRecorded -> ValueNull


documentKindCode :: DocumentKind -> Text
documentKindCode = \case
    Invoice -> "invoice"
    Receipt -> "receipt"
    CreditNote -> "credit-note"
    DebitNote -> "debit-note"
    DeliveryNote -> "delivery-note"
    Contract -> "contract"
    PurchaseOrder -> "purchase-order"
    BankStatement -> "bank-statement"
    CardStatement -> "card-statement"
    PaymentNotice -> "payment-notice"
    OtherBusinessDocument other -> "other:" <> other
