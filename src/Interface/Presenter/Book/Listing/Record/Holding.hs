-- | 証憑・取込・資産・照合・報告書の詳細（設計書 11.7、FR-HIS-004）。
module Interface.Presenter.Book.Listing.Record.Holding
    ( evidenceDetail
    , importDetail
    , assetDetail
    , reconciliationDetail
    , reportDetail
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Text qualified as T

import Application.Port.Resolve.Reference
import Domain.Book
import Domain.Redaction (isRedacted)
import Domain.Shared.DateRange (rangeEnd, rangeStart)
import Domain.Shared.Ref (EntityRef (..))
import Interface.Catalog.Cli.Listing
import Interface.Catalog.Finance.FinanceList (financeColumns)
import Interface.Catalog.Language (Language)
import Interface.Controller.Finance.FinanceList (FinanceTab (EvidenceCheckTab))
import Interface.Presenter.Book.Listing.Common
import Interface.Presenter.Book.Listing.Pending
import Interface.Presenter.Finance.FinanceList
    ( financeCells
    , financeRows
    , financeSubject
    , presentFinance
    )
import Interface.Presenter.Reporting.Figure (figureName)
import Interface.Presenter.Table (renderTable)
import Interface.Presenter.Traceability.Explain
import Query.Traceability

import Domain.Asset qualified as Asset
import Domain.Evidence qualified as E
import Domain.Ingestion qualified as Ingestion
import Domain.Reconciliation qualified as Rec
import Domain.Reporting qualified as Report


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
            [ Report.figureKey f
            , indented depth (figureName lang (Report.figureKey f) (Report.figureLabel f))
            , yen (Report.figureAmount f)
            ]
                : concatMap (figure (depth + 1)) (Report.figureChildren f)
