{-# LANGUAGE RecordWildCards #-}

-- | 報告書・書き出し・統合のベンチ。
module Bench.Export (exportBenchmarks) where

import Control.Monad (foldM)
import Data.Foldable (toList)
import Data.Functor ((<&>))
import Data.List (unsnoc)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import Data.Time.Calendar (fromGregorian)
import Data.UUID.Types (fromWords)
import Test.Tasty.Bench

import Data.ByteString qualified as BS

import Bench.Material
import Domain.Book (TxHeader (..), bookChart, bookHead, bookLedger, bookYears)
import Domain.Book.Account (AccountType (..))
import Domain.Book.Merge (conflictReport, mergeBranches, mergedTx)
import Domain.Book.Transaction (TxLink (..))
import Domain.Decision (PeriodEffect (..))
import Domain.Event (DomainEvent (..))
import Domain.Shared.Id (Id (..))
import Domain.Shared.Money (Currency (JPY), Money (..))
import Domain.Shared.Reason (mkReason)
import Infrastructure.ExportFile (renderExport)
import Query.Export
    ( AdvisorDocument (AdvisorBlueReturn)
    , ExportFormat (..)
    , advisorExport
    , allExport
    , emptyExportScope
    , hledgerExport
    , inspectionExport
    , journalExport
    , traceExport
    )
import Query.Traceability (projectTrace)
import Support.History

import Domain.Book.Account qualified as Account
import Domain.Period.FiscalYear qualified as Year
import Domain.Reporting qualified as Report


exportBenchmarks :: Material -> [Benchmark]
exportBenchmarks Material {..} =
    [ bgroup
        "sync"
        [ bench
            "merge diverged (closing)"
            ( whnf
                ( either (const 0) (length . show . mergedTx)
                    . mergeBranches (Id (fromWords 0 0 0 9101)) mempty
                )
                (diverged closing)
            )
        , bench
            "conflict report (closing)"
            (whnf (either (const 0) (length . show) . conflictReport) (diverged closing))
        ]
    , bgroup
        "reporting"
        [ bench
            "balance sheet (300 transactions)"
            (whnf (either (const ()) deepForce . Report.report (reportContextOf many)) (balanceSheetOf many))
        , bench
            "restate with 100 effects (300 transactions)"
            (whnf (either (const ()) deepForce . amend many restatement) (issuedOf many))
        , bench
            "reclassify (300 transactions)"
            (whnf (either (const ()) deepForce . amend many reclassification) (issuedOf many))
        , bench
            "compare 36 finalized reports with the books (300 transactions)"
            (whnf (\h -> length (driftedOf h reports)) many)
        ]
    , bgroup
        "export"
        [ bench
            "journal csv (300 transactions)"
            ( whnf
                ( either (const 0) (BS.length . renderExport [])
                    . journalExport ExportCsv emptyExportScope
                    . historyState
                )
                many
            )
        , bench
            "journal json (300 transactions)"
            ( whnf
                ( either (const 0) (BS.length . renderExport [])
                    . journalExport ExportJson emptyExportScope
                    . historyState
                )
                many
            )
        , bench
            "trace json (rich)"
            ( whnf
                ( \h -> case projectTrace (txsOf h) of
                    Left _ -> 0
                    Right projection ->
                        BS.length (renderExport [] (traceExport emptyExportScope Nothing projection))
                )
                rich
            )
        , bench
            "inspection json (rich)"
            ( whnf
                ( \h -> case projectTrace (txsOf h) of
                    Left _ -> 0
                    Right projection ->
                        either
                            (const 0)
                            (BS.length . renderExport [])
                            (inspectionExport ExportJson emptyExportScope (historyState h) projection)
                )
                rich
            )
        , bench
            "hledger (300 transactions)"
            ( whnf
                ( either (const 0) (BS.length . renderExport [])
                    . hledgerExport emptyExportScope
                    . historyState
                )
                many
            )
        , bench
            "advisor json (300 transactions)"
            ( whnf
                ( either (const 0) (BS.length . renderExport [])
                    . advisorExport ExportJson emptyExportScope (Just AdvisorBlueReturn)
                    . historyState
                )
                many
            )
        , bench
            "all json (rich)"
            ( whnf
                ( \h -> case projectTrace (txsOf h) of
                    Left _ -> 0
                    Right projection ->
                        either
                            (const 0)
                            (BS.length . renderExport [])
                            (allExport emptyExportScope (historyState h) projection)
                )
                rich
            )
        ]
    ]
    where
        -- 比べる報告書は先に作っておき、台帳の集計は毎回やり直す。
        reports = yearOfReports many


-- | 履歴の現在の Tx を基準にした報告の文脈。
reportContextOf :: History -> Report.ReportContext
reportContextOf h =
    Report.ReportContext
        (bookChart s)
        (bookLedger s)
        (bookYears s)
        (fromMaybe (Id (fromWords 0 0 0 0)) (bookHead s))
        []
    where
        s = historyState h


balanceSheetOf :: History -> Report.ReportSpec
balanceSheetOf h =
    Report.ReportSpec
        Report.BalanceSheet
        (Report.AsOfDay (fromGregorian 2027 12 31))
        Report.PostedOnly
        (Report.snapshotTransaction (reportContextOf h))
        1


reportId :: Report.ReportId
reportId = Id (fromWords 0 0 0 1)


-- | 貸借対照表を確定・承認・交付した状態。途中で拒否されたら空。
issuedOf :: History -> Report.ReportState
issuedOf h = either (const Report.emptyReports) id $ do
    finalization <- Report.finalize (reportContextOf h) reportId (balanceSheetOf h) Report.emptyReports
    finalized <- case finalization of
        Report.NewReport event -> Right (Report.applyEvent Report.emptyReports event)
        Report.ExistingReport _ -> Left Report.LineageMismatch
    approved <-
        Report.applyEvent finalized <$> Report.approveReport reportId (fromGregorian 2027 12 31) finalized
    Report.applyEvent approved
        <$> Report.issueReport
            reportId
            (Report.Issuance (fromGregorian 2028 1 5) Report.Delivery "owner" Nothing Nothing)
            approved


restatement, reclassification :: Report.ReportLineage
restatement = Report.Restates reportId (Id (fromWords 0 0 0 2) :| [])
reclassification = either (error . show) (Report.Reclassifies reportId) (mkReason "bench")


driftedOf :: History -> [Report.FinalizedReport] -> [Report.FinalizedReport]
driftedOf h = Report.driftedReports (bookChart s) (bookLedger s) (bookYears s)
    where
        s = historyState h


-- | 1 年の各月末の、試算表・貸借対照表・損益計算書を確定した状態（毎月の締めで増える報告書と同じ数）。
yearOfReports :: History -> [Report.FinalizedReport]
yearOfReports h = either (error . show) Report.allReports (foldM finalized Report.emptyReports (zip [1 ..] specs))
    where
        finalized reports (n, specification) =
            Report.finalize (reportContextOf h) (Id (fromWords 0 0 1 n)) specification reports <&> \case
                Report.NewReport event -> Report.applyEvent reports event
                Report.ExistingReport _ -> reports
        specs =
            [ (balanceSheetOf h) {Report.reportKind = kind, Report.reportRange = range}
            | month <- [1 .. 12]
            , let
                end = fromGregorian 2027 month 31
            , kind <- [Report.TrialBalance, Report.BalanceSheet, Report.IncomeStatement]
            , Just range <- [Report.standingRange kind end (bookYears (historyState h))]
            ]


-- | 交付済みの貸借対照表を修正する。修正再表示では、資産と負債の科目に 50 組の影響額を置く。
amend
    :: History
    -> Report.ReportLineage
    -> Report.ReportState
    -> Either Report.ReportError Report.Finalization
amend h lineage =
    Report.amendReport
        (Report.AmendContext chart (bookYears s) effects)
        (Id (fromWords 0 0 0 3))
        (Report.ReportEdition "amended" [] lineage)
    where
        s = historyState h
        chart = bookChart s
        effects =
            [ (Id (fromWords 0 0 0 2), PeriodEffect year account (Money JPY units) Nothing)
            | year <- take 1 (map Year.fiscalYearId (Year.fiscalYears (bookYears s)))
            , (account, units) <- take 100 (cycle (zip (accountsOf Asset <> accountsOf Liability) [1, -1]))
            ]
        accountsOf kind = take 1 [Account.accountId a | a <- Account.findAllAccounts chart, Account.accountType a == kind]


-- | 末端から空の Tx で二つに分岐した履歴（統合・競合判定の計測用）。
diverged :: History -> [(TxHeader, [DomainEvent])]
diverged h = case unsnoc txs of
    Nothing -> txs
    Just (_, (tipHeader, _)) ->
        let
            branch n = tipHeader {txId = Id (fromWords 0 0 0 n), txLink = Follows (txId tipHeader)}
        in
            txs <> [(branch 9101, []), (branch 9102, [])]
    where
        txs = [(header, toList events) | (header, events) <- historyTxs h]
