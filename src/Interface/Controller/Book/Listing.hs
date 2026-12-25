{- | 記録を読むコマンドの入口（設計書 11.2）：一覧・検索・未確定の確認・残高・報告・法定保存・保存先。

帳簿を開き、識別子を解決し、読み取りモデルを照会して示す。帳簿を変えず、業務規則を持たない。
端末の Tx が分岐して待っているときは、表示がこの端末の側のものであることを添える。
-}
module Interface.Controller.Book.Listing
    ( runListing
    )
where

import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.Functor ((<&>))
import Data.List (sortOn)
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian)
import Data.Time.LocalTime (ZonedTime, getZonedTime, localDay, zonedTimeToLocalTime, zonedTimeZone)
import Data.UUID.Types (UUID)

import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Application.Command.Error (AppError (InvalidRequest))
import Application.Port.Resolve.Error (RequestError)
import Application.Port.Resolve.Reference
import Domain.Book
import Domain.Book.Context (managementContext)
import Domain.Contract (contractContent, contractCounterparty, contractId)
import Domain.Contract.Apportionment (apportionmentNumber)
import Domain.Ledger.Journal (EntryStatus (Draft))
import Domain.LegalRule (LegalRule (..), adoptedRuleSets, ruleIdText, ruleSetRules)
import Domain.Management (findRecurring, recurringId)
import Domain.Period.FiscalYear (findNamedRange)
import Domain.Reporting (ReportBasis (..), ReportKind (..), ReportRange (..))
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.DateRange (containsDay, mkDateRange, rangeEnd, rangeStart)
import Domain.Shared.Ref (EntityRef (..))
import Domain.Tax (taxAssessmentId)
import Infrastructure.OpenBook
import Interface.Catalog.Cli.Listing
import Interface.Catalog.Cli.Status (StatusText (NoBook), statusText)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Token (defaultActorName)
import Interface.Cli.Listing
import Interface.Controller.Master.MasterList (MasterTab (..))
import Interface.Presenter.Book.Listing
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Contract.Apportionment
    ( apportionmentDocument
    , apportionmentNote
    , presentApportionment
    , presentApportionmentCandidates
    , presentApportionments
    , presentSeveral
    )
import Interface.Presenter.Contract.Schedule
import Interface.Presenter.Export.Export
    ( presentExportFileError
    , presentExportWarnings
    , presentExportWritten
    )
import Interface.Presenter.Failure (labelsFor, plainLabels, presentFailure)
import Interface.Presenter.History.Diff (presentDiffError)
import Interface.Presenter.History.Log (presentReferenceError)
import Interface.Presenter.Journal.Correction (presentCorrectionTiming)
import Interface.Presenter.Management.Recurring (presentRecurring, presentRecurringList)
import Interface.Presenter.Management.Reversal (presentReversals)
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Interface.Presenter.Reporting.Lineage (presentReportLineage)
import Interface.Presenter.Reporting.Subsequent (presentSubsequentError, presentSubsequentEvents)
import Interface.Presenter.Tax.Assessment (presentTaxAssessment, presentTaxAssessments)
import Interface.Presenter.Traceability.Explain
import Query.ApportionmentView (ApportionmentView (..), apportionmentViews, matchingApportionments)
import Query.CorrectionView (correctionTiming)
import Query.Diff (DiffError (DiffHistory))
import Query.Explanation (entitySummary, explainBalance, explainDecision, explainEntity)
import Query.FinancialView
import Query.History (RecordedAt (..), asRecordedAt, historyAt, knowledgeAt)
import Query.PreservationView
import Query.RecordSearch
import Query.RecurringView (recurringRecords, recurringView, rovRecurring)
import Query.Reference (resolveReference)
import Query.ReportLineageView (reportLineageView)
import Query.ReversalView (reversalView)
import Query.ScheduleView (ScheduleView, matchingSchedules, scheduleViews, viewContract)
import Query.StatementTable (statementTable)
import Query.SubsequentEventView (SubsequentEventView (knownThrough), subsequentEvents)
import Query.TaxAssessmentView (TaxAssessmentView (viewAssessment), taxAssessmentViews)
import Query.Traceability

import Domain.Asset qualified as Asset
import Domain.Book.Account qualified as Account
import Domain.Evidence qualified as Evidence
import Domain.Fact qualified as Fact
import Domain.Ingestion qualified as Ingestion
import Domain.Master.Counterparty qualified as Counterparty
import Domain.Preservation qualified as P
import Domain.Storage qualified as S
import Query.SubaccountBalanceView qualified as Split


runListing :: Language -> KeyStore -> UUID -> FilePath -> Listing -> IO Outcome
runListing lang keys peer root wanted =
    openBook keys peer (declaredUser defaultActorName) root >>= \case
        Left err -> pure (Outcome (presentFailure lang plainLabels (NotSaved err)) 4)
        Right book
            | isNothing (openedRepository book) ->
                pure (Outcome (Notice Failed [statusText lang NoBook]) 4)
            | otherwise -> do
                now <- getZonedTime
                noted book <$> answer lang now root book wanted
    where
        noted book (Outcome (Notice tone body) code) =
            Outcome (Notice tone (body <> [listingText lang DivergedNote | openedDiverged book])) code


answer :: Language -> ZonedTime -> FilePath -> OpenBook -> Listing -> IO Outcome
answer lang now root book = \case
    EvidenceLocations wanted -> case resolveEvidence (bookEvidence state) wanted of
        Left errors -> pure (refused errors)
        Right i -> do
            rows <-
                traverse
                    (\l -> (l,) . fmap TE.decodeUtf8Lenient <$> openLocator book (S.locationLocator (S.locationInput l)))
                    (S.findActiveLocationsOf i (bookStorage state))
            pure (shown (presentLocations lang state rows))
    LoanSchedule wanted asOf (ScheduleFile out) -> writing out do
        view <- loanWanted lang today book wanted asOf
        document <- first pure (scheduleDocument lang state view)
        pure (document, scheduleNotes lang view)
    ApportionmentOf wanted chosen asOf (Just out) -> writing out do
        views <- apportionmentWanted lang today book wanted chosen asOf
        pure (apportionmentDocument lang state views, [apportionmentNote lang])
    other -> pure (either (Outcome . Notice Failed <*> const 1) shown (pureAnswer other))
    where
        state = openedState book
        today = localDay (zonedTimeToLocalTime now)
        shown body = Outcome (Notice Succeeded body) 0
        -- 文書と、書き出したときに添える注意
        writing out = \case
            Left lines' -> pure (Outcome (Notice Failed lines') 1)
            Right (document, notes) -> do
                written <- writeExport root out (renderExport [] document)
                pure case written of
                    Left err -> Outcome (Notice Failed [presentExportFileError lang err]) 4
                    Right () ->
                        shown (presentExportWritten lang out document : presentExportWarnings lang document <> notes)
        refused errors = Outcome (Notice Failed (requestProblem errors)) 1
        requestProblem = noticeLines . presentFailure lang (labelsFor state) . Refused . InvalidRequest
        named :: Either [RequestError] a -> Either [Text] a
        named = first requestProblem
        failing :: ListingText -> Either [Text] a
        failing text = Left [listingText lang text]
        known = bookTransactionIds state
        projection = first (pure . presentTraceError lang state) (projectTrace (openedTxHistory book))
        traced :: Either TraceError a -> Either [Text] a
        traced = first (pure . presentTraceError lang state)

        -- 記録軸の時点。省略すれば今の記録
        recorded = \case
            Nothing -> Right state
            Just reference -> do
                point <-
                    first
                        (pure . presentReferenceError lang known)
                        (resolveReference (zonedTimeZone now) (openedTxHistory book) reference)
                first (pure . presentDiffError lang known . DiffHistory) (asRecordedAt point (openedTxHistory book))

        period name = maybe (failing (UnknownPeriod name)) Right (findNamedRange name (bookYears state))
        account = named . resolveAccountAny state

        recurringAt day = recurringView day (managementContext state) (bookManagement state) (bookEvidence state)

        pureAnswer :: Listing -> Either [Text] [Text]
        pureAnswer = \case
            Records query -> do
                accountId <- traverse account (queryAccount query)
                counterparty <-
                    named (traverse (resolveCounterparty (bookCounterparties state)) (queryCounterparty query))
                p <- projection
                pure . presentRecords lang state $
                    findRecords
                        ( RecordFilter
                            (queryKinds query)
                            (queryFrom query)
                            (queryTo query)
                            (queryAmount query)
                            accountId
                            counterparty
                            (queryText query)
                        )
                        p
            OneRecord kinds wanted -> do
                ref <- target kinds wanted
                p <- projection
                explained <- case ref of
                    EntityNode (RefDecision i) -> presentDecisionExplanation lang state <$> traced (explainDecision p i)
                    _ -> presentEntityExplanation lang state <$> traced (explainEntity p ref)
                timing <- correctionOf p ref
                pure (presentRecord lang today state ref (timing <> explained))
            MasterRows wanted ->
                Right $
                    presentMasterTable
                        lang
                        today
                        ( case wanted of
                            OfficeTable -> OfficesTab
                            CounterpartyTable -> CounterpartiesTab
                            TemplateTable -> TemplatesTab
                        )
                        state
            AccountRows element -> Right (presentAccounts lang today element state)
            AccountBalance wanted asOf scope -> do
                i <- account wanted
                let
                    day = fromMaybe today asOf
                    split = Split.subaccountBalanceView (bookChart state) (bookLedger state) i day
                case scope of
                    EachSubaccount -> Right (presentSubaccountBalances lang state split)
                    OneSubaccount raw -> do
                        sub <- subaccount i raw
                        Right $
                            presentSubaccountBalances
                                lang
                                state
                                (withOnly sub split)
                    WholeAccount -> do
                        p <- projection
                        presentBalanceExplanation lang state <$> traced (explainBalance p i (Just (AsOfDay day)))
            Subaccounts wanted -> presentSubaccounts lang today state <$> account wanted
            KnownFacts day -> Right (presentKnownFacts lang state day (knowledgeAt day state))
            FiscalPeriods -> Right (presentPeriods lang state)
            ClosingCheck wanted -> do
                range <- period (either id id wanted)
                Right (presentClosingCheck lang state (readiness emptyCheckInputs range state))
            TaxAssessments -> Right (presentTaxAssessments lang state (taxAssessmentViews (openedTxHistory book) state))
            TaxAssessmentOf wanted -> do
                i <- named (resolveTaxAssessment (bookTax state) wanted)
                Right $
                    concat
                        [ presentTaxAssessment lang state v
                        | v <- taxAssessmentViews (openedTxHistory book) state
                        , taxAssessmentId (viewAssessment v) == i
                        ]
            TaxpayerNow -> Right (presentTaxpayer lang state)
            TaxpayerHistory -> Right (presentTaxpayerHistory lang state)
            LoanSchedules asOf wanted -> do
                counterparty <- named (traverse (resolveCounterparty (bookCounterparties state)) wanted)
                Right . presentScheduleList lang state (fromMaybe today asOf) $
                    [ view
                    | view <- scheduleViews today asOf (openedTxHistory book) state
                    , maybe True ((`elem` contractCounterparty (contractContent (viewContract view)))) counterparty
                    ]
            Apportionments asOf wanted -> do
                counterparty <- named (traverse (resolveCounterparty (bookCounterparties state)) wanted)
                Right . presentApportionments lang state (fromMaybe today asOf) $
                    [ view
                    | view <- apportionmentViews today asOf (openedTxHistory book) state
                    , maybe
                        True
                        (`elem` contractCounterparty (contractContent (apportionedContract view)))
                        counterparty
                    ]
            ApportionmentOf wanted chosen asOf _ ->
                apportionmentWanted lang today book wanted chosen asOf <&> \case
                    [view] -> presentApportionment lang state known view
                    several -> presentSeveral lang state several
            LoanSchedule wanted asOf detail -> do
                view <- loanWanted lang today book wanted asOf
                case detail of
                    OnePayment one -> presentPayments lang state known view one
                    WholeSchedule -> Right (presentWholeSchedule lang state known view)
                    ComparedSchedule -> Right (presentComparison lang state known view)
                    _ -> Right (presentComingPayments lang state known view)
            RecurringList asOf ->
                let
                    reference = fromMaybe today asOf
                in
                    Right (presentRecurringList lang state reference (recurringAt reference))
            RecurringOf wanted asOf -> do
                i <- named (resolveRecurring (bookManagement state) wanted)
                let
                    reference = fromMaybe today asOf
                Right $
                    concat
                        [ presentRecurring
                            lang
                            state
                            known
                            reference
                            (recurringRecords (openedTxHistory book) i)
                            recurring
                            [v | v <- recurringAt reference, recurringId (rovRecurring v) == i]
                        | recurring <- toList (findRecurring i (bookManagement state))
                        ]
            ReversalList asOf ->
                let
                    reference = fromMaybe today asOf
                in
                    Right . presentReversals lang state reference $
                        reversalView reference (bookManagement state) (bookLedger state)
            OpenItems query -> do
                past <- recorded (itemsAt query)
                accountId <- traverse account (itemsAccount query)
                counterparty <-
                    named (traverse (resolveCounterparty (bookCounterparties state)) (itemsCounterparty query))
                let
                    asOf = fromMaybe today (itemsAsOf query)
                    rows = (if itemsAll query then openItemRows else clearingRows) asOf past
                Right $
                    presentOpenItems
                        lang
                        past
                        asOf
                        [ r
                        | r <- rows
                        , maybe True (== clearingAccountId r) accountId
                        , maybe True ((== clearingCounterpartyId r) . Just) counterparty
                        , clearingOverdue r || not (itemsOverdue query)
                        ]
            UnresolvedObservations ->
                Right . presentObservations lang state $
                    sortOn
                        (Ingestion.rowDate . Ingestion.observationNormalized)
                        [ o
                        | o <- Ingestion.allObservations (bookIngestion state)
                        , Ingestion.observationResolution o == Ingestion.Unresolved
                        ]
            MatchesFor wanted -> do
                i <- named (resolveObservation (bookIngestion state) wanted)
                Right . presentMatches lang state $
                    Ingestion.matchCandidates
                        counterpartyNameOf
                        i
                        [ (Fact.factId f, Fact.revisionContent (Fact.currentRevision f))
                        | f <- Fact.allFacts (bookFacts state)
                        , Fact.factStatus f `elem` [Fact.Draft, Fact.Confirmed]
                        ]
                        (bookIngestion state)
            ReviewList -> do
                p <- projection
                rows <-
                    traverse
                        (\(reason, ref) -> (reason,) . entitySummary <$> traced (explainEntity p ref))
                        (reviewItems state)
                Right (presentReview lang state rows)
            DepreciationSchedule wanted -> do
                i <- named (resolveResource (bookAssets state) wanted)
                case (Asset.findResource i (bookAssets state), Asset.findValuation i (bookAssets state)) of
                    (Just resource, Just valuation) -> Right (presentSchedule lang state resource valuation)
                    _ -> Right [listingText lang NoRows]
            Statements query -> statement query
            LineageOf wanted -> do
                i <- named (resolveReport (bookReports state) wanted)
                Right (foldMap (presentReportLineage lang state) (reportLineageView i (bookReports state)))
            SubsequentTo wanted -> do
                i <- named (resolveReport (bookReports state) wanted)
                view <-
                    first (pure . presentSubsequentError lang state) (subsequentEvents (openedTxHistory book) i state)
                -- 一覧の内容も、一覧を作った時点のものを示す
                let
                    asApproved = maybe Right (historyAt . AtTransaction) (knownThrough view) (openedTxHistory book)
                p <-
                    either (const projection) (first (pure . presentTraceError lang state) . projectTrace) asApproved
                Right (presentSubsequentEvents lang state p i view)
            PreservationStatus wanted name -> do
                range <- traverse period name
                chosen <- traverse (named . resolveEvidence (bookEvidence state)) wanted
                Right case chosen of
                    Just i ->
                        concatMap
                            (presentPreservationDetail lang state)
                            [r | r <- preservationRows state, rowEvidence r == i]
                    Nothing ->
                        presentPreservation
                            lang
                            state
                            [r | r <- electronicRows state, maybe True (`containsDay` rowTransactionDay r) range]
            RetentionList wanted -> do
                chosen <- traverse (named . resolveEvidence (bookEvidence state)) wanted
                Right . presentRetention lang state $
                    [r | r <- retentionRows today state, maybe True (== P.obligationEvidence (retentionOf r)) chosen]
            LegalRules wanted ->
                let
                    rules = concatMap ruleSetRules (adoptedRuleSets (bookLegalRules state))
                in
                    Right case wanted of
                        Nothing -> presentRules lang rules
                        Just name -> case [r | r <- rules, ruleIdText (ruleId r) == name] of
                            [] -> [listingText lang NoRules]
                            found -> concatMap (presentRule lang) found
            StorageDetail wanted -> do
                i <- named (resolveStorage (bookStorage state) wanted)
                Right $
                    foldMap
                        (\provider -> presentStorage lang (displayStorageIn (bookStorage state) i) provider (held i))
                        (S.findStorage i (bookStorage state))
            EvidenceLocations _ -> Right []

        -- 訂正の区別は、その仕訳を記録した時点の締めの状態で決まる（後の締めや再開で変えない）
        correctionOf p = \case
            EntityNode (RefJournal i)
                | Just tx <- summaryRecordedIn =<< nodeSummary p (EntityNode (RefJournal i)) -> do
                    past <-
                        first
                            (pure . presentDiffError lang known . DiffHistory)
                            (asRecordedAt (AtTransaction (txRefId tx)) (openedTxHistory book))
                    Right (map (presentCorrectionTiming lang past) (toList (correctionTiming past i)))
            _ -> Right []

        -- 受け付ける種類の記録だけを返す
        target kinds wanted = do
            ref <-
                named
                    ( if kinds == [AccountNode]
                        then EntityNode . RefAccount <$> resolveAccountAny state wanted
                        else resolveNodeRef state wanted
                    )
            if nodeKindOf ref `elem` kinds then Right ref else failing WrongKind

        subaccount i raw =
            case [ Account.subaccountId s
                 | s <- foldMap (toList . Account.subaccountsOf) (Account.findAccount i (bookChart state))
                 , Account.subaccountCode s == raw
                    || displayNode state (EntityNode (RefSubaccount (Account.subaccountId s))) == raw
                 ] of
                found : _ -> Right found
                [] -> failing (BadReference raw)

        withOnly sub v =
            let
                rows = [r | r <- Split.balanceRows v, Split.balanceSubaccount r == Just sub]
            in
                v {Split.balanceRows = rows, Split.balanceAccountTotal = sum (map Split.balanceAmount rows)}

        counterpartyNameOf i =
            Counterparty.counterpartyName . Counterparty.counterpartyContent
                <$> Counterparty.findCounterparty i (bookCounterparties state)

        held i =
            length
                [ l
                | e <- Evidence.findAllEvidence (bookEvidence state)
                , l <- S.findActiveLocationsOf (Evidence.evidenceId e) (bookStorage state)
                , S.locationStorage (S.locationInput l) == i
                ]

        statement :: StatementQuery -> Either [Text] [Text]
        statement query = do
            past <- recorded (statementAt query)
            chosen <- traverse period (statementPeriod query)
            accountId <- traverse account (statementAccount query)
            let
                from = maybe (statementFrom query) (Just . rangeStart) chosen
                to = fromMaybe today (maybe (statementTo query) (Just . rangeEnd) chosen)
                drafts = statementDrafts query
            range <-
                maybe
                    (failing BadReportRange)
                    Right
                    (mkDateRange (fromMaybe (min to (fromGregorian 1 1 1)) from) to)
            let
                scope = case from of
                    Just start -> [listingText lang (RangeNote (T.show start) (T.show to))]
                    Nothing -> [listingText lang (AsOfNote (T.show to))]
                during row = containsDay range row
                asOf = AsOfDay to
                table kind span' =
                    first
                        (const [listingText lang BadReportRange])
                        ( presentStatement lang kind scope drafts
                            <$> statementTable kind span' (if drafts then IncludingDrafts else PostedOnly) past
                        )
            case statementKind query of
                BalanceSheetTable -> table BalanceSheet asOf
                TrialBalanceTable -> table TrialBalance (maybe asOf (const (During range)) from)
                -- 損益は期間の表なので、始まりがなければ選べない
                IncomeStatementTable
                    | isNothing from -> failing BadReportRange
                    | otherwise -> table IncomeStatement (During range)
                JournalTable ->
                    Right $
                        scope
                            <> presentJournalTable
                                lang
                                past
                                [ r
                                | r <- sortOn (\r -> (bookDate r, bookEntry r)) (journalBook past)
                                , during (bookDate r)
                                , drafts || bookStatus r /= Draft
                                ]
                LedgerTable ->
                    Right $
                        scope
                            <> presentLedgerTable
                                lang
                                past
                                [ r
                                | r <- generalLedger past
                                , during (ledgerDate r)
                                , Just (ledgerAccountCode r)
                                    == (Account.code <$> (accountId >>= (`Account.findAccount` bookChart past)))
                                ]


{- | 語が指す契約の期間配分。番号を省けば、その契約のものすべて。
契約が一つに決まらなければ、選ばずに候補を示す。
-}
apportionmentWanted
    :: Language -> Day -> OpenBook -> Text -> Maybe Int -> Maybe Day -> Either [Text] [ApportionmentView]
apportionmentWanted lang today book wanted chosen asOf = case found of
    first' : rest
        | all ((== contractOf first') . contractOf) rest
        , numbered@(_ : _) <- filter isChosen found ->
            Right numbered
        | all ((== contractOf first') . contractOf) rest -> Left (candidates [])
    several -> Left (candidates several)
    where
        state = openedState book
        views = apportionmentViews today asOf (openedTxHistory book) state
        contractOf = contractId . apportionedContract
        isChosen view = all (== apportionmentNumber (apportionmentAsOf view)) chosen
        candidates = presentApportionmentCandidates lang state wanted
        found = case resolveContract (bookContracts state) wanted of
            Right i -> filter ((== i) . contractOf) views
            Left _ -> matchingApportionments wanted views


{- | 語が指す契約の予定。ID で引けなければ、題名と取引先の名前から探す。
一つに決まらなければ、選ばずに候補を示す。
-}
loanWanted :: Language -> Day -> OpenBook -> Text -> Maybe Day -> Either [Text] ScheduleView
loanWanted lang today book wanted asOf = case chosen of
    [view] -> Right view
    several -> Left (presentCandidates lang state wanted several)
    where
        state = openedState book
        views = scheduleViews today asOf (openedTxHistory book) state
        chosen = case resolveContract (bookContracts state) wanted of
            Right i -> filter ((== i) . contractId . viewContract) views
            Left _ -> matchingSchedules wanted views
