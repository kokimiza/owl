-- | 記録の一覧と、一件の詳細
module Interface.Presenter.Book.Listing.Record
    ( presentRecords
    , presentRecord
    , journalLinesOf
    , factDetail
    , policyDetail
    , evidenceDetail
    , importDetail
    , assetDetail
    , reconciliationDetail
    , reportDetail
    )
where

import Data.Maybe (isJust, maybeToList)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Text qualified as T

import Application.Port.Resolve.Reference
import Domain.Book
import Domain.Book.Account (findAccount)
import Domain.Redaction (isRedacted)
import Domain.Shared.DateRange (rangeEnd, rangeStart)
import Domain.Shared.Money (RoundingMethod (..))
import Domain.Shared.Reason (reasonToText)
import Domain.Shared.Ref (EntityRef (..))
import Interface.Catalog.Cli.Listing
import Interface.Catalog.Finance.FinanceList (financeColumns)
import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Token (factKindTokens, tokenOf)
import Interface.Controller.Finance.FinanceList (FinanceTab (EvidenceCheckTab))
import Interface.Controller.Master.MasterList (MasterTab (..))
import Interface.Presenter.Book.Listing.Common
import Interface.Presenter.Book.Listing.Pending
import Interface.Presenter.Finance.FinanceList
    ( financeCells
    , financeRows
    , financeSubject
    , presentFinance
    )
import Interface.Presenter.Master.MasterList
import Interface.Presenter.Table (renderTable)
import Interface.Presenter.Traceability.Explain
import Query.FinancialView
import Query.Traceability

import Domain.Asset qualified as Asset
import Domain.Book.Account qualified as Account
import Domain.Evidence qualified as E
import Domain.Fact qualified as Fact
import Domain.Ingestion qualified as Ingestion
import Domain.Policy qualified as Policy
import Domain.Reconciliation qualified as Rec
import Domain.Reporting qualified as Report
import Query.MasterView qualified as MasterView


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
    , financeSubject row == Just (RecordSubject (EntityNode (RefEvidence i)))
    , (label, value) <- zip (financeColumns lang EvidenceCheckTab) (financeCells row)
    ]
        <> foldMap original (E.findEvidence i (bookEvidence state))
    where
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
