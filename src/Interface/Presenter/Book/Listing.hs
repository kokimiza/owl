{- | プレゼンター：記録を読むコマンドの表示（設計書 11.2・11.4）。

一覧は表と件数、一件の詳細は項目の一覧に続けて由来と関係（'presentEntityExplanation'）を示す。
法令に基づく判定には規則の版・出典・一次資料の確認日を必ず添える（設計書 11.5、6.19.3）。
-}
module Interface.Presenter.Book.Listing
    ( presentRecords
    , presentRecord
    , presentMasterTable
    , presentAccounts
    , presentSubaccounts
    , presentSubaccountBalances
    , presentPeriods
    , presentTaxpayer
    , presentTaxpayerHistory
    , presentOpenItems
    , presentObservations
    , presentMatches
    , presentReview
    , presentSchedule
    , presentStatement
    , presentJournalTable
    , presentLedgerTable
    , presentPreservation
    , presentPreservationDetail
    , presentRetention
    , presentRules
    , presentRule
    , presentLocations
    , presentStorage
    , presentKnownFacts
    , presentClosingCheck
    )
where

import Data.Foldable (toList)
import Data.Maybe (fromMaybe, isJust, listToMaybe, maybeToList)
import Data.Ratio (denominator, numerator)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Application.Port.Resolve.Reference
import Domain.Book
import Domain.Book.Account
    ( AccountId
    , AccountType
    , findAccount
    , findSubaccount
    , subaccountCode
    , subaccountName
    , subaccountStatus
    )
import Domain.Book.Context (findBookPeriod)
import Domain.LegalRule
import Domain.Master.Counterparty (registrationNumberText)
import Domain.Period.FiscalYear
import Domain.Redaction (isRedacted)
import Domain.Shared.Check
import Domain.Shared.DateRange (rangeEnd, rangeStart)
import Domain.Shared.Id (PolicyRef, displayPolicyRef)
import Domain.Shared.IdResolution (displayIdAmong)
import Domain.Shared.Money (Money, RoundingMethod (..), minor)
import Domain.Shared.Reason (reasonToText)
import Domain.Shared.Ref (EntityRef (..))
import Interface.Catalog.Cli.Listing
import Interface.Catalog.Cli.Originals
    ( availabilityText
    , complianceText
    , operationText
    , providerText
    )
import Interface.Catalog.Finance.FinanceList (FinanceText (SideName), financeColumns, financeText)
import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Retro (spaceText)
import Interface.Catalog.Token (factKindTokens, tokenOf)
import Interface.Controller.Finance.FinanceList (FinanceTab (EvidenceCheckTab, GeneralLedgerTab))
import Interface.Controller.Master.MasterList (MasterTab (..))
import Interface.Presenter.Finance.FinanceList
    ( financeCells
    , financeDetail
    , financeRows
    , presentFinance
    )
import Interface.Presenter.LegalRule.Review (RuleBasisRow (..), presentRuleBasis)
import Interface.Presenter.Master.MasterList
import Interface.Presenter.Table (renderTable)
import Interface.Presenter.Taxpayer.Method (presentEligibility)
import Interface.Presenter.Traceability.Explain
import Query.FinancialView
import Query.History (KnownFact (..))
import Query.MasterView (chartViewWithBalances, sectionElement, sectionRows)
import Query.PreservationView
import Query.RecordSearch (ReviewReason (..))
import Query.StatementTable (StatementRow (..))
import Query.SubaccountBalanceView
    ( SubaccountBalance (balanceSubaccount)
    , SubaccountBalanceView (..)
    , subaccountBalanceView
    )
import Query.Traceability

import Domain.Asset qualified as Asset
import Domain.Book.Account qualified as Account
import Domain.Evidence qualified as E
import Domain.Fact qualified as Fact
import Domain.Ingestion qualified as Ingestion
import Domain.LegalRule qualified as Rule
import Domain.Policy qualified as Policy
import Domain.Preservation qualified as P
import Domain.Reconciliation qualified as Rec
import Domain.Reporting qualified as Report
import Domain.Storage qualified as S
import Domain.Taxpayer qualified as Tax
import Query.MasterView qualified as MasterView
import Query.SubaccountBalanceView qualified as Split


say :: Language -> ListingText -> Text
say = listingText


-- | 表と件数。行がなければその旨だけを示す。
table :: Language -> [ListingText] -> [[Text]] -> [Text]
table lang header = tableOf lang (map (say lang) header)


tableOf :: Language -> [Text] -> [[Text]] -> [Text]
tableOf lang header = \case
    [] -> [say lang NoRows]
    rows -> renderTable header rows <> [say lang (RowCount (length rows))]


pairs :: Language -> [(ListingText, Text)] -> [Text]
pairs lang = map (\(label, value) -> say lang (Pair (say lang label) value))


orNone :: Language -> (a -> Text) -> Maybe a -> Text
orNone lang = maybe (say lang NoValue)


yen :: Money -> Text
yen = groupDigits . minor


yesNo :: Language -> Bool -> Text
yesNo lang b = say lang (if b then YesValue else NoAnswer)


joinedText :: [Text] -> Text
joinedText = T.intercalate columnGap


accountText :: BookState -> AccountId -> Text
accountText state i =
    maybe
        mempty
        (\a -> T.concat [Account.code a, nameSeparator, Account.name a])
        (findAccount i (bookChart state))


-- 記録の一覧と詳細 -----------------------------------------------------------

presentRecords :: Language -> BookState -> [NodeSummary] -> [Text]
presentRecords lang state summaries =
    table
        lang
        [IdColumn, KindColumn, DateColumn, LabelColumn, AmountColumn, StatusColumn]
        [ [ displayNode state (summaryRef s)
          , kindWord lang (summaryKind s)
          , orNone lang T.show (summaryDate s)
          , labelText lang (summaryLabel s)
          , orNone lang yen (summaryAmount s)
          , statusWord lang (summaryStatus s)
          ]
        | s <- summaries
        ]


-- | 一件の詳細：種類ごとの項目に続けて、由来と関係を示す。
presentRecord :: Language -> Day -> BookState -> NodeRef -> [Text] -> [Text]
presentRecord lang today state ref explained = detail <> explained
    where
        detail = case ref of
            TemplateNodeRef _ -> masterDetail TemplatesTab
            FigureNode _ -> []
            EntityNode entity -> case entity of
                RefJournal i -> say lang LinesHeading : journalLinesOf lang [r | r <- journalBook state, bookEntry r == i]
                RefFact i -> foldMap (factDetail lang state) (Fact.findFact i (bookFacts state))
                RefPolicy i -> foldMap (policyDetail lang) (Policy.findPolicyVersion i (bookPolicies state))
                RefEvidence i -> evidenceDetail lang today state i
                RefImport i -> foldMap (importDetail lang state) (Ingestion.findImport i (bookIngestion state))
                RefResource i -> foldMap (assetDetail lang today state) (Asset.findResource i (bookAssets state))
                RefReconciliation i ->
                    foldMap (reconciliationDetail lang state) (Rec.findReconciliation i (bookReconciliation state))
                RefReport i -> foldMap (reportDetail lang) (Report.findReport i (bookReports state))
                RefOffice _ -> masterDetail OfficesTab
                RefCounterparty _ -> masterDetail CounterpartiesTab
                RefAccount i -> accountDetail (accountCode i)
                RefSubaccount _ -> []
                _ -> []
        accountCode i = maybe mempty Account.code (findAccount i (bookChart state))
        shown = displayNode state ref
        -- 一覧と同じ見出しと値を、項目の一覧として示す
        masterDetail tab =
            let
                screen = presentMaster lang today tab state
            in
                [ say lang (Pair label value)
                | ItemRow item cells <- masterRows screen
                , itemKey item == Just shown
                , (label, value) <- zip (masterHeader screen) cells
                ]
        accountDetail wanted =
            let
                screen = presentMaster lang today AccountsTab state
            in
                [ say lang (Pair label (T.strip value))
                | ItemRow (AccountItem row) cells <- masterRows screen
                , MasterView.chartCode row == wanted
                , not (isJust (MasterView.chartOwner row))
                , (label, value) <- zip (masterHeader screen) cells
                ]


itemKey :: MasterItem -> Maybe Text
itemKey = \case
    OfficeItem i _ -> Just i
    CounterpartyItem i _ -> Just i
    TemplateItem i _ _ -> Just i
    ContractItem i _ _ -> Just i
    DeadlineItem i _ -> Just i
    PaymentItem i _ -> Just i
    AccountItem _ -> Nothing


journalLinesOf :: Language -> [JournalBookRow] -> [Text]
journalLinesOf lang rows =
    renderTable
        ( map
            (say lang)
            [ SideColumn
            , AccountColumn
            , SubaccountColumn
            , AmountColumn
            , CounterpartyColumn
            , DueColumn
            , MemoColumn
            ]
        )
        [ [ sideText lang line
          , T.concat [bookLineAccountCode line, nameSeparator, bookLineAccountName line]
          , orNone lang id (bookLineSubaccountName line)
          , groupDigits (bookLineAmount line)
          , orNone lang id (bookLineCounterparty line)
          , orNone lang T.show (bookLineDueDate line)
          , orNone lang id (bookLineMemo line)
          ]
        | row <- rows
        , line <- bookDebitLines row <> bookCreditLines row
        ]


sideText :: Language -> BookLine -> Text
sideText lang = financeText lang . SideName . bookLineSide


factDetail :: Language -> BookState -> Fact.BusinessEvent -> [Text]
factDetail lang state fact =
    pairs lang $
        [ (KindColumn, tokenOf factKindTokens (Fact.kind content))
        , (DateColumn, T.show (Fact.occurredOn (Fact.dates content)))
        , (LabelColumn, Fact.description content)
        , (AmountColumn, yen (Fact.amount content))
        ,
            ( CounterpartyColumn
            , orNone lang (displayCounterpartyIn (bookCounterparties state)) (Fact.counterparty content)
            )
        ]
            <> [(ItemsColumn, item) | item <- Fact.items content]
            <> [(ContractColumn, c) | c <- maybeToList (Fact.contract content)]
            <> [ (RevisionColumn, T.show (Fact.revisionNumber (Fact.currentRevision fact)))
               , (KnownColumn, knownDay (Fact.revisionKnownOn (Fact.currentRevision fact)))
               ]
    where
        content = Fact.revisionContent (Fact.currentRevision fact)


knownDay :: Fact.KnownOn -> Text
knownDay = \case
    Fact.Declared day -> T.show day
    Fact.DefaultedToRecordedDay day -> T.show day


policyDetail :: Language -> Policy.PolicyVersion -> [Text]
policyDetail lang version =
    pairs
        lang
        [ (FromColumn, T.show (Policy.versionEffectiveFrom version))
        ,
            ( TransitionItem
            , say lang case Policy.policyTransition content of
                Policy.Prospective -> ProspectiveValue
                Policy.Retrospective -> RetrospectiveValue
            )
        ,
            ( RoundingItem
            , say lang case Policy.policyRounding content of
                Down -> RoundDownValue
                Up -> RoundUpValue
                HalfUp -> RoundHalfUpValue
                HalfEven -> RoundHalfEvenValue
            )
        , (ThresholdItem, yen (Policy.capitalizationThreshold content))
        , (DecisionRulesItem, T.show (maybe 0 length (Policy.policyRules content)))
        , (ReasonColumn, reasonToText (Policy.versionReason version))
        ]
    where
        content = Policy.versionContent version


evidenceDetail :: Language -> Day -> BookState -> E.EvidenceId -> [Text]
evidenceDetail lang today state i =
    [ say lang (Pair label value)
    | row <- financeRows (presentFinance lang today EvidenceCheckTab mempty state)
    , any (shown `T.isInfixOf`) (financeDetail row)
    , (label, value) <- zip (financeColumns lang EvidenceCheckTab) (financeCells row)
    ]
        <> foldMap original (E.findEvidence i (bookEvidence state))
    where
        shown = displayEvidenceIn (bookEvidence state) i
        original e =
            pairs
                lang
                [ (FileColumn, E.artifactOriginalName (E.originalArtifact e))
                , (AcquiredColumn, T.show (E.acquiredAt (E.artifactAcquisition (E.originalArtifact e))))
                , (MemoColumn, orNone lang id (E.evidenceNote e))
                ]
                <> [say lang OriginalRemoved | isRedacted (E.artifactId (E.originalArtifact e)) (bookRedactions state)]


importDetail :: Language -> BookState -> Ingestion.ImportBatch -> [Text]
importDetail lang state batch =
    pairs
        lang
        [ (AccountColumn, accountText state (Ingestion.batchAccount batch))
        , (MethodColumn, displayProfile (Ingestion.batchProfile batch))
        ,
            ( CoverageColumn
            , maybe (say lang NoValue) (rangeText lang . coverage) (Ingestion.batchCoverage batch)
            )
        ]
        <> ( say lang RowsHeading
                : presentObservations
                    lang
                    state
                    (Ingestion.findBatchObservations (Ingestion.importId batch) (bookIngestion state))
           )
    where
        coverage = \case
            Ingestion.DeclaredCoverage r -> (rangeStart r, rangeEnd r)
            Ingestion.InferredCoverage r -> (rangeStart r, rangeEnd r)


rangeText :: Language -> (Day, Day) -> Text
rangeText lang (from, to) = say lang (RangeNote (T.show from) (T.show to))


assetDetail :: Language -> Day -> BookState -> Asset.EconomicResource -> [Text]
assetDetail lang today state resource =
    pairs
        lang
        [ (NameColumn, Asset.resourceName input)
        , (AcquiredColumn, T.show (Asset.acquiredOn input))
        , (AvailableColumn, orNone lang T.show (Asset.availableOn input))
        , (SerialColumn, orNone lang id (Asset.serialNumber input))
        ]
        <> foldMap valued (Asset.findValuation (Asset.resourceId resource) (bookAssets state))
    where
        input = Asset.resourceInput resource
        valued valuation =
            pairs
                lang
                [ (CostColumn, yen (Asset.valuationCost valuation))
                , (CarryingColumn, yen (Asset.carryingAmount valuation (bookLedger state) today))
                ]
                <> ( say lang EstimatesHeading
                        : renderTable
                            (map (say lang) [FromColumn, CarryingColumn, LifeColumn, ResidualColumn])
                            [ [T.show (Asset.estimateEffectiveFrom v), yen (Asset.estimateBase v), T.show life, yen residual]
                            | v <- Asset.valuationEstimates valuation
                            , let
                                Asset.EstimateInput life residual = Asset.estimateInput v
                            ]
                   )


reconciliationDetail :: Language -> BookState -> Rec.Reconciliation -> [Text]
reconciliationDetail lang state r =
    pairs lang $
        [ (AccountColumn, accountText state (Rec.reconciliationAccount r))
        , (CoverageColumn, rangeText lang (rangeStart covered, rangeEnd covered))
        ]
            <> case Rec.reconciliationStatus r of
                Rec.ReconciliationDraft -> []
                Rec.ReconciliationConfirmedStatus _ result -> resultPairs result
                Rec.ReconciliationSupersededStatus _ _ result -> resultPairs result
    where
        covered = Rec.reconciliationCoverage r
        resultPairs result =
            [ (StatementBalanceColumn, orNone lang yen (Rec.statementBalance result))
            , (LedgerBalanceColumn, yen (Rec.ledgerBalance result))
            , (DifferenceColumn, orNone lang yen (Rec.difference result))
            , (UnexplainedColumn, orNone lang yen (Rec.unexplained result))
            ,
                ( UnmatchedColumn
                , joinedText $
                    map (displayObservationIn (bookIngestion state)) (Rec.unmatchedObservations result)
                        <> map (displayLineIn (bookLedger state)) (Rec.unmatchedLines result)
                )
            ]


reportDetail :: Language -> Report.FinalizedReport -> [Text]
reportDetail lang r =
    say lang FiguresHeading
        : renderTable
            (map (say lang) [CodeColumn, NameColumn, AmountColumn])
            (concatMap (figure 0) (Report.statementFigures (Report.finalizedStatement r)))
    where
        figure depth f =
            [Report.figureKey f, indented depth (Report.figureLabel f), yen (Report.figureAmount f)]
                : concatMap (figure (depth + 1)) (Report.figureChildren f)


indented :: Int -> Text -> Text
indented depth value = T.replicate (2 * depth) spaceText <> value


-- マスタ・科目・期間 ---------------------------------------------------------

-- | マスタの表。先頭の列に、ほかのコマンドの引数に使える短縮 ID を置く。
presentMasterTable :: Language -> Day -> MasterTab -> BookState -> [Text]
presentMasterTable lang today tab state =
    tableOf
        lang
        (say lang IdColumn : masterHeader screen)
        [fromMaybe mempty (itemKey item) : cells | ItemRow item cells <- masterRows screen]
    where
        screen = presentMaster lang today tab state


-- | 科目の表（会計要素・親子・コードの順、FR-MST-006）。字下げが階層を示す。
presentAccounts :: Language -> Day -> Maybe AccountType -> BookState -> [Text]
presentAccounts lang today element state =
    tableOf
        lang
        (masterHeader screen)
        [ cells
        | ItemRow (AccountItem row) cells <- masterRows screen
        , maybe
            True
            (const (MasterView.chartCode row `elem` wanted || MasterView.chartOwner row `elem` map Just wanted))
            element
        ]
    where
        screen = presentMaster lang today AccountsTab state
        wanted =
            [ MasterView.chartCode row
            | sec <- chartViewWithBalances today state
            , Just (sectionElement sec) == element
            , row <- sectionRows sec
            ]


presentSubaccounts :: Language -> Day -> BookState -> AccountId -> [Text]
presentSubaccounts lang today state account =
    table
        lang
        [IdColumn, CodeColumn, NameColumn, BalanceColumn, StatusColumn]
        [ [ displayNode state (EntityNode (RefSubaccount i))
          , subaccountCode sub
          , subaccountName sub
          , groupDigits (Split.balanceAmount r)
          , statusWord lang case subaccountStatus sub of
                Account.Active -> NodeActive
                Account.Inactive reason -> NodeInactive reason
          ]
        | r <- balanceRows (subaccountBalanceView (bookChart state) (bookLedger state) account today)
        , Just i <- [balanceSubaccount r]
        , Just sub <- [findSubaccount account i (bookChart state)]
        ]


-- | 補助科目ごとの残高と、科目全体の残高（借方を正とする）。
presentSubaccountBalances :: Language -> BookState -> SubaccountBalanceView -> [Text]
presentSubaccountBalances lang state v =
    say lang (AsOfNote (T.show (balanceAsOf v)))
        : renderTable
            (map (say lang) [SubaccountColumn, BalanceColumn])
            ( [ [maybe (say lang NoSubaccount) named (balanceSubaccount r), groupDigits (Split.balanceAmount r)]
              | r <- balanceRows v
              ]
                <> [[say lang TotalRow, groupDigits (balanceAccountTotal v)]]
            )
    where
        named i =
            maybe
                (displayNode state (EntityNode (RefSubaccount i)))
                (\s -> T.concat [subaccountCode s, nameSeparator, subaccountName s])
                (findSubaccount (balanceAccount v) i (bookChart state))


presentPeriods :: Language -> BookState -> [Text]
presentPeriods lang state =
    table
        lang
        [YearColumn, PeriodColumn, FromColumn, ToColumn, StatusColumn]
        [ [y, p, T.show (periodStart period), T.show (periodEnd period), status (periodStart period)]
        | year <- fiscalYears (bookYears state)
        , let
            FiscalYearId y = fiscalYearId year
        , period <- toList (periods year)
        , let
            PeriodId p = periodId period
        ]
    where
        status start = say lang case findBookPeriod state start of
            InPeriod _ Open -> OpenPeriod
            InPeriod _ Closed -> ClosedPeriod
            NoFiscalYear -> NoValue


-- 納税者 ---------------------------------------------------------------------

presentTaxpayer :: Language -> BookState -> [Text]
presentTaxpayer lang state = case Tax.findTaxpayer (bookTaxpayer state) of
    Nothing -> [say lang NoTaxpayer]
    Just taxpayer ->
        pairs
            lang
            [ (LegalNameColumn, Tax.legalName (Tax.taxpayerContent taxpayer))
            , (BusinessNameColumn, orNone lang id (Tax.businessName (Tax.taxpayerContent taxpayer)))
            ]
            <> profileTable lang [(p, method p taxpayer, Nothing) | p <- Tax.currentProfiles taxpayer]
            <> concat
                [ say lang (Pair (Tax.taxPeriodText (Tax.profilePeriod p)) (methodText lang (Just m)))
                    : presentEligibility lang state (Just (Tax.methodEligibility m))
                | p <- Tax.currentProfiles taxpayer
                , Just m <- [method p taxpayer]
                ]
    where
        method p = listToMaybe . Tax.methodHistory (Tax.profilePeriod p)


-- | 課税期間ごとの記録の履歴（訂正した記録と理由を残す。新しい記録が先頭）。
presentTaxpayerHistory :: Language -> BookState -> [Text]
presentTaxpayerHistory lang state = case Tax.findTaxpayer (bookTaxpayer state) of
    Nothing -> [say lang NoTaxpayer]
    Just taxpayer ->
        profileTable
            lang
            [ (Tax.recordedProfile r, Nothing, Tax.recordedCorrection r)
            | p <- Tax.currentProfiles taxpayer
            , r <- Tax.profileHistory (Tax.profilePeriod p) taxpayer
            ]
            <> table
                lang
                [PeriodColumn, MethodColumn, RuleSetColumn]
                [ [ Tax.taxPeriodText (Tax.methodPeriod m)
                  , methodText lang (Just m)
                  , ruleSetVersionText (Tax.methodRules m)
                  ]
                | p <- Tax.currentProfiles taxpayer
                , m <- Tax.methodHistory (Tax.profilePeriod p) taxpayer
                ]


profileTable :: Language -> [(Tax.PeriodProfile, Maybe Tax.TaxPeriodMethod, Maybe reason)] -> [Text]
profileTable lang rows =
    table
        lang
        [ PeriodColumn
        , FromColumn
        , ToColumn
        , TaxpayerTypeColumn
        , FilingColumn
        , ConsumptionTaxColumn
        , InvoiceColumn
        , MethodColumn
        , BaseTaxableColumn
        , BaseSalesColumn
        , RuleSetColumn
        ]
        [ [ Tax.taxPeriodText (Tax.profilePeriod p)
          , T.show (rangeStart (Tax.profileRange p))
          , T.show (rangeEnd (Tax.profileRange p))
          , say lang case Tax.profileTaxpayerType p of
                Rule.IndividualBusiness -> IndividualType
                Rule.Corporation -> CorporationType
          , say lang case Tax.profileFiling p of
                Tax.BlueReturn -> BlueFiling
                Tax.WhiteReturn -> WhiteFiling
          , say lang case Tax.profileConsumptionTax p of
                TaxableBusiness -> TaxableStatus
                ExemptBusiness -> ExemptStatus
          , case Tax.profileInvoice p of
                Tax.Registered number on -> joinedText [registrationNumberText number, T.show on]
                Tax.NotRegistered -> say lang NotRegisteredInvoice
          , methodText lang method
          , orNone lang yen (Tax.profileBaseTaxableSales p)
          , orNone lang yen (Tax.profileBaseSales p)
          , ruleSetVersionText (Tax.profileRules p)
          ]
        | (p, method, _) <- rows
        ]


methodText :: Language -> Maybe Tax.TaxPeriodMethod -> Text
methodText lang = \case
    Nothing -> say lang MethodUndecided
    Just m -> say lang case Tax.selectedMethod (Tax.methodSelection m) of
        Tax.GeneralTaxation -> GeneralMethod
        Tax.SimplifiedTaxation -> SimplifiedMethod
        Tax.SpecialTwoTenths -> TwoTenthsMethod
        Tax.SpecialThreeTenths -> ThreeTenthsMethod


-- 未消込・照合・未確定 -------------------------------------------------------

presentOpenItems :: Language -> BookState -> Day -> [ClearingRow] -> [Text]
presentOpenItems lang state asOf rows =
    say lang (AsOfNote (T.show asOf))
        : table
            lang
            [ IdColumn
            , DateColumn
            , AccountColumn
            , CounterpartyColumn
            , LabelColumn
            , OriginalColumn
            , SettledColumn
            , RemainingColumn
            , DueColumn
            , OverdueColumn
            ]
            [ [ displayLineIn (bookLedger state) (clearingLine r)
              , T.show (clearingDate r)
              , T.concat [clearingAccountCode r, nameSeparator, clearingAccountName r]
              , orNone lang id (clearingCounterparty r)
              , clearingDescription r
              , groupDigits (clearingOriginal r)
              , groupDigits (clearingOriginal r - clearingRemaining r)
              , groupDigits (clearingRemaining r)
              , orNone lang T.show (clearingDueDate r)
              , if clearingOverdue r then say lang YesValue else say lang NoValue
              ]
            | r <- rows
            ]


presentObservations :: Language -> BookState -> [Ingestion.Observation] -> [Text]
presentObservations lang state observations =
    table
        lang
        [IdColumn, DateColumn, LabelColumn, CounterpartyColumn, AmountColumn, StatusColumn]
        [ [ displayObservationIn (bookIngestion state) (Ingestion.observationId o)
          , T.show (Ingestion.rowDate row)
          , Ingestion.rowDescription row
          , orNone lang id (Ingestion.rowCounterparty row)
          , yen (Ingestion.rowAmount row)
          , say lang case Ingestion.observationResolution o of
                Ingestion.Unresolved -> UnresolvedStatus
                Ingestion.Duplicate _ _ -> DuplicateStatus
                Ingestion.Identified {} -> IdentifiedStatus
                Ingestion.Ignored _ -> IgnoredStatus
          ]
        | o <- observations
        , let
            row = Ingestion.observationNormalized o
        ]


presentMatches :: Language -> BookState -> [Ingestion.MatchCandidate] -> [Text]
presentMatches lang state candidates =
    table
        lang
        [IdColumn, MatchColumn]
        [ [displayNode state (EntityNode ref), joinedText (map reasonOf reasons)]
        | Ingestion.MatchCandidate ref reasons <- candidates
        ]
        <> [say lang FactMatchHint | any isFact candidates]
        <> [say lang ObservationMatchHint | not (all isFact candidates)]
    where
        isFact = \case
            Ingestion.MatchCandidate (RefFact _) _ -> True
            _ -> False
        reasonOf = \case
            Ingestion.AmountEqual -> say lang MatchAmount
            Ingestion.DateWithin days -> say lang (MatchDate (fromInteger days))
            Ingestion.ReferenceEqual ref -> say lang (MatchReference ref)
            Ingestion.CounterpartySimilar _ -> say lang MatchCounterparty
            Ingestion.DescriptionSimilar _ -> say lang MatchDescription


-- | 未確定の事項と、それぞれを確定する次のコマンド（FR-DEC-007）。
presentReview :: Language -> BookState -> [(ReviewReason, NodeSummary)] -> [Text]
presentReview lang state rows = case rows of
    [] -> [say lang NothingToReview]
    _ ->
        table
            lang
            [StatusColumn, IdColumn, DateColumn, LabelColumn, AmountColumn, CommandColumn]
            [ [ say lang case reason of
                    DraftFactReason -> ReviewDraftFact
                    ProposedDecisionReason -> ReviewProposedDecision
                    ProposedAssessmentReason -> ReviewProposedAssessment
                    StaleDecisionReason -> ReviewStaleDecision
                    StaleAssessmentReason -> ReviewStaleAssessment
                    DraftJournalReason -> ReviewDraftJournal
              , shown
              , orNone lang T.show (summaryDate s)
              , labelText lang (summaryLabel s)
              , orNone lang yen (summaryAmount s)
              , reviewCommand reason shown
              ]
            | (reason, s) <- rows
            , let
                shown = displayNode state (summaryRef s)
            ]


-- 固定資産・報告 -------------------------------------------------------------

{- | 償却の予定。月ごとの償却額と、その月までの予定を引いた帳簿価額（見積りの改訂があれば改訂後の額から続く）。
確定した償却があるかも示す。
-}
presentSchedule :: Language -> BookState -> Asset.EconomicResource -> Asset.AssetValuation -> [Text]
presentSchedule lang state resource valuation =
    table
        lang
        [MonthColumn, ChargeColumn, CarryingColumn, PostedColumn]
        [ [ T.show (Asset.chargeMonth c)
          , yen (Asset.chargeAmount c)
          , groupDigits (cost - total)
          , yesNo lang (hasPosted (Asset.chargeMonth c))
          ]
        | (c, total) <- zip charges (drop 1 (scanl (+) 0 (map (minor . Asset.chargeAmount) charges)))
        ]
    where
        hasPosted month = case findBookPeriod state month of
            InPeriod period _ -> Asset.hasPostedDepreciation (Asset.resourceId resource) period (bookLedger state)
            NoFiscalYear -> False
        cost = minor (Asset.valuationCost valuation)
        charges = Asset.schedule resource valuation


-- | 確定していない報告。適用した方針と、下書きを含むか・確定していないことを必ず示す。
presentStatement
    :: Language -> Report.ReportKind -> [Text] -> Bool -> ([StatementRow], [PolicyRef]) -> [Text]
presentStatement lang kind scope drafts (rows, policies) =
    scope
        <> [say lang (PolicyNote (joinedText (map displayPolicyRef policies)))]
        <> tableOf
            lang
            (map (say lang) [NameColumn, DebitColumn, CreditColumn, AmountColumn])
            [ [ indented (statementDepth r) (statementLabel r)
              , groupDigits (statementDebit r)
              , groupDigits (statementCredit r)
              , groupDigits (statementAmount r)
              ]
            | r <- rows
            ]
        -- 貸借対照表と損益計算書は、科目の通常の側を正で示す
        <> [say lang SignNote | kind == Report.TrialBalance]
        <> [say lang DraftsIncludedNote | drafts]
        <> [say lang ProvisionalNote]


presentJournalTable :: Language -> BookState -> [JournalBookRow] -> [Text]
presentJournalTable lang state rows =
    table
        lang
        [ IdColumn
        , DateColumn
        , SideColumn
        , AccountColumn
        , SubaccountColumn
        , AmountColumn
        , CounterpartyColumn
        , LabelColumn
        ]
        [ [ displayEntryIn (bookLedger state) (bookEntry row)
          , T.show (bookDate row)
          , sideText lang line
          , T.concat [bookLineAccountCode line, nameSeparator, bookLineAccountName line]
          , orNone lang id (bookLineSubaccountName line)
          , groupDigits (bookLineAmount line)
          , orNone lang id (bookLineCounterparty line)
          , bookDescription row
          ]
        | row <- rows
        , line <- bookDebitLines row <> bookCreditLines row
        ]


presentLedgerTable :: Language -> BookState -> [LedgerRow] -> [Text]
presentLedgerTable lang state rows =
    tableOf
        lang
        (say lang IdColumn : financeColumns lang GeneralLedgerTab)
        [ [ displayEntryIn (bookLedger state) (ledgerEntry r)
          , T.show (ledgerDate r)
          , T.concat [ledgerAccountCode r, nameSeparator, ledgerAccountName r]
          , joinedText (ledgerCounterAccounts r)
          , ledgerDescription r
          , orNone lang id (ledgerCounterparty r)
          , groupDigits (ledgerDebit r)
          , groupDigits (ledgerCredit r)
          , groupDigits (ledgerRunningBalance r)
          ]
        | r <- rows
        ]


-- 法定保存・規則 -------------------------------------------------------------

presentPreservation :: Language -> BookState -> [PreservationRow] -> [Text]
presentPreservation lang state rows =
    table
        lang
        [IdColumn, DateColumn, ProfileColumn, ResultColumn, EvaluatedColumn]
        [ [ displayEvidenceIn (bookEvidence state) (rowEvidence r)
          , T.show (rowTransactionDay r)
          , profileText lang (rowProfile r)
          , maybe (say lang NotEvaluatedYet) (complianceText lang . P.complianceResult) (rowLatest r)
          , orNone lang (T.show . P.complianceEvaluatedAt) (rowLatest r)
          ]
        | r <- rows
        ]
        <> basisLines lang state (concat [P.complianceRules a | Just a <- map rowLatest rows])


-- | 一つの証憑の状況と、要件ごとの所見。
presentPreservationDetail :: Language -> BookState -> PreservationRow -> [Text]
presentPreservationDetail lang state row =
    presentPreservation lang state [row]
        <> case rowLatest row of
            Nothing -> []
            Just a -> say lang RequirementsHeading : map finding (P.complianceFindings a)
    where
        finding = \case
            P.Satisfied r -> say lang (Pair (requirement r) (say lang SatisfiedFinding))
            P.Unsatisfied r p -> say lang (Pair (requirement r) (joinedText [say lang UnsatisfiedFinding, problem p]))
            P.Undetermined r p -> say lang (Pair (requirement r) (joinedText [say lang UndeterminedFinding, problem p]))
        requirement =
            say lang . \case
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
            say lang . \case
                P.Unclassified -> ProbUnclassified
                P.NoObligation -> ProbNoObligation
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
                P.NoSearchCapability -> ProbNoSearch
                P.NotEvaluatedByOwl -> ProbNotByOwl
                P.DocumentClassUnknown -> ProbDocumentClass
                P.ScanInfoMissing -> ProbScanMissing
                P.ScanValueUnknown item -> ProbScanUnknown item
                P.ResolutionTooLow actual limit -> ProbTooLow actual limit
                P.GradationTooLow actual limit -> ProbTooLow actual limit
                P.ColorScanRequired -> ProbColor


profileText :: Language -> P.PreservationProfile -> Text
profileText lang =
    say lang . \case
        P.ElectronicTransactionPreservation -> ElectronicProfile
        P.ScannerPreservation -> ScannerProfile
        P.ElectronicBookPreservation -> BookProfile
        P.TaxDocumentPreservation -> TaxDocumentProfile
        P.NonStatutoryReference -> ReferenceProfile
        P.PendingClassification -> PendingProfile


-- | 判定に使った規則の版・出典・一次資料の確認（同じ規則は一度だけ）と、保証でない旨。
basisLines :: Language -> BookState -> [LegalRuleRef] -> [Text]
basisLines lang state refs = case Map.elems rules of
    [] -> []
    used -> concatMap basis used <> [say lang NotAuthority]
    where
        rules =
            Map.fromList
                [ ((i, version), rule)
                | LegalRuleRef i version _ <- refs
                , Just rule <- [findAdoptedRule i version (bookLegalRules state)]
                ]
        basis rule = let row = presentRuleBasis lang rule in [basisRule row, basisSource row, basisCheck row]


presentRetention :: Language -> BookState -> [RetentionRow] -> [Text]
presentRetention lang state rows =
    table
        lang
        [ObligationColumn, EvidenceColumn, PeriodColumn, CategoryColumn, UntilColumn]
        [ [ displayObligationIn (bookPreservation state) (P.obligationId o)
          , displayEvidenceIn (bookEvidence state) (P.obligationEvidence o)
          , Tax.taxPeriodText (P.obligationPeriod o)
          , say lang case P.obligationCategory (P.obligationInput o) of
                P.StatutoryBooks -> StatutoryBooksCategory
                P.OtherBooks -> OtherBooksCategory
                P.FinancialStatements -> StatementsCategory
                P.CashTransactionDocuments -> CashCategory
                P.OtherDocuments -> OtherCategory
                P.RelatedPartySpecifiedMatters -> RelatedPartyCategory
          , say lang case retentionState r of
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
        <> [say lang RetentionNote | not (null rows)]


presentRules :: Language -> [LegalRule] -> [Text]
presentRules lang rules = case rules of
    [] -> [say lang NoRules]
    _ ->
        table
            lang
            [RuleColumn, EffectiveColumn, ValueColumn, CheckColumn]
            [ [ T.concat [ruleIdText (ruleId r), nameSeparator, T.show (ruleVersionNumber (ruleVersion r))]
              , effectiveText r
              , ruleValueText lang (value r)
              , basisCheck (presentRuleBasis lang r)
              ]
            | r <- rules
            ]
    where
        effectiveText r =
            joinedText
                [T.show (appliesFrom (effective r)), orNone lang T.show (appliesUntil (effective r))]


presentRule :: Language -> LegalRule -> [Text]
presentRule lang r =
    [basisRule basis, basisSource basis, url (source r), basisCheck basis]
        <> pairs
            lang
            ( [(NameColumn, n) | n <- maybeToList (ruleName r)]
                <> [ (FromColumn, T.show (appliesFrom (effective r)))
                   , (ToColumn, orNone lang T.show (appliesUntil (effective r)))
                   , (ValueColumn, ruleValueText lang (value r))
                   ]
                <> [(ConditionColumn, c) | Condition c <- preconditions r]
            )
    where
        basis = presentRuleBasis lang r


ruleValueText :: Language -> RuleValue -> Text
ruleValueText lang = \case
    RetentionPeriod _ years -> say lang (YearsValue years)
    Percentage rate ->
        let
            percent = rate * 100
        in
            say lang . PercentValue $
                if denominator percent == 1
                    then T.show (numerator percent)
                    else T.show (fromRational percent :: Double)
    AmountCap m -> yen m
    Threshold m -> yen m
    MinimumCount n -> T.show n
    Flag b -> yesNo lang b
    DeadlinePeriod _ -> say lang DeadlineRuleValue
    AllocationOrder _ -> say lang AllocationOrderValue


-- 保存先 ---------------------------------------------------------------------

-- | 原本の所在。所在の文字列は、この端末の鍵で開けたときだけ示す。
presentLocations :: Language -> BookState -> [(S.StorageLocation, Maybe Text)] -> [Text]
presentLocations lang state rows =
    table
        lang
        [StorageColumn, LocatorColumn, CustodianColumn, AvailabilityColumn, ObservedColumn, VerifiedColumn]
        [ [ displayIdAmong stores (S.locationStorage input)
          , orNone lang id locator
          , S.locationCustodian input
          , orNone lang (availabilityText lang . S.observedAvailability) (S.currentObservation l)
          , orNone lang (T.show . S.observedAt) (S.currentObservation l)
          , orNone lang T.show (S.lastVerifiedAt l)
          ]
        | (l, locator) <- rows
        , let
            input = S.locationInput l
        ]
        <> [say lang ObservationNote | not (null rows)]
    where
        stores = map S.storageId (S.findAllStorage (bookStorage state))


presentStorage :: Language -> Text -> S.StorageProvider -> Int -> [Text]
presentStorage lang shown provider held =
    pairs
        lang
        [ (IdColumn, shown)
        , (KindColumn, providerText lang (S.providerType input))
        , (CapabilityColumn, joinedText (map (operationText lang) (toList (S.capabilities input))))
        , (LocatorColumn, say lang (RowCount held))
        ]
    where
        input = S.storageInput provider


-- 知っていた事実・締め -------------------------------------------------------

presentKnownFacts :: Language -> BookState -> Day -> [KnownFact] -> [Text]
presentKnownFacts lang state day known =
    say lang (AsOfNote (T.show day))
        : table lang [IdColumn, RevisionColumn, LabelColumn, KnownColumn] (map row known)
            <> [say lang KnownNote]
    where
        row = \case
            KnownRevision i r ->
                [ displayFactIn (bookFacts state) i
                , T.show (Fact.revisionNumber r)
                , Fact.description (Fact.revisionContent r)
                , knownDay (Fact.revisionKnownOn r)
                ]
            KnownRetraction i reason on -> [displayFactIn (bookFacts state) i, say lang NoValue, reasonToText reason, knownDay on]
            KnownErrorAssessment i on ->
                [displayAssessmentIn (bookAssessments state) i, say lang NoValue, say lang NoValue, knownDay on]


-- | 締めの検証の結果。状態は語で示す（UX-009）。
presentClosingCheck :: Language -> BookState -> [CheckResult] -> [Text]
presentClosingCheck lang state checks =
    renderTable
        (map (say lang) [CheckIdColumn, StatusColumn, LabelColumn, FindingsColumn])
        [ [ checkId c
          , say lang case checkStatus c of
                Passed -> PassedCheck
                Info -> InfoCheck
                Warning -> WarningCheck
                Error -> ErrorCheck
                NotChecked -> UncheckedCheck
                NotApplicable -> NotApplicableCheck
          , maybe mempty (say lang) (checkName (checkId c))
          , joinedText [displayNode state (EntityNode ref) | Finding refs <- checkFindings c, ref <- refs]
          ]
        | c <- checks
        ]
        <> [say lang (if any (isBlocking . checkStatus) checks then ClosingBlocked else ClosingReady)]
        <> [say lang ClosingAcknowledge | any (requiresAcknowledgement . checkStatus) checks]
