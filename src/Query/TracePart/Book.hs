-- | 記録の読み取り：消込・照合・報告・マスタ
module Query.TracePart.Book
    ( changedClearings
    , changedReconciliations
    , allReconciliations
    , PairedLine (..)
    , changedPairs
    , changedReports
    , contributionsInScope
    , changedResources
    , allCloses
    , allAssessments
    , allAccounts
    , allOffices
    , allCounterparties
    , allTemplates
    )
where

import Data.Maybe (fromMaybe, mapMaybe)

import Data.Set qualified as Set

import Domain.Book
    ( bookAssessments
    , bookAssets
    , bookChart
    , bookClearing
    , bookClosings
    , bookCounterparties
    , bookJournalTemplates
    , bookLedger
    , bookOffices
    , bookReconciliation
    , bookReports
    )
import Domain.Shared.DateRange (containsDay)
import Domain.Shared.Id (LineId (..))
import Domain.Shared.Money (Money, toMoney)
import Domain.Shared.Reads (Reads, reading)
import Query.TracePart.Scope
import Query.TracePart.Source

import Domain.Assessment qualified as Assessment
import Domain.Asset qualified as Asset
import Domain.Book.Account qualified as Account
import Domain.Clearing qualified as Clearing
import Domain.Closing qualified as Closing
import Domain.Ledger.Journal qualified as Journal
import Domain.Master.Counterparty qualified as Counterparty
import Domain.Master.JournalTemplate qualified as JournalTemplate
import Domain.Master.Office qualified as Office
import Domain.Reconciliation qualified as Reconciliation
import Domain.Reporting qualified as Report


changedClearings :: Reads Source [Clearing.Clearing]
changedClearings = scoped PartClearing bookClearing scopeClearings Clearing.findClearing Clearing.findAllClearings


changedReconciliations :: Reads Source [Reconciliation.Reconciliation]
changedReconciliations =
    scoped
        PartReconciliation
        bookReconciliation
        scopeReconciliations
        Reconciliation.findReconciliation
        Reconciliation.allReconciliations


allReconciliations :: Reads Source [Reconciliation.Reconciliation]
allReconciliations = Reconciliation.allReconciliations <$> whole PartReconciliation bookReconciliation


-- | 照合の組と、組にした明細の金額（明細がなければ 'Nothing'）。
data PairedLine = PairedLine {
    pairedIn :: Reconciliation.Reconciliation
    , pairedBy :: Reconciliation.Pair
    , pairedAmount :: Maybe Money
    }


{- | 照合が変わった Tx ではその照合のすべての組を、仕訳だけが変わった Tx では、その仕訳の明細の組だけを返す
（すべての照合を毎回たどらない）。組にできる明細は照合の科目と期間の中のものだけ（'Reconciliation.validatePair'）
なので、仕訳の科目と会計日を含む照合だけを調べる（消えた仕訳があれば、すべての照合）。
-}
changedPairs :: Reads Source [PairedLine]
changedPairs =
    select
        <$> whole PartReconciliation bookReconciliation
        <*> changedReconciliations
        <*> whole PartLedger bookLedger
        -- すべてを作るときは、照合の側で作り終えている
        <*> reading (Source PartLedger \scope _ -> fromMaybe Set.empty (scopeEntries scope))
    where
        select state changedRecs entries touchedEntries =
            [paired rec pair | rec <- changedRecs, pair <- Reconciliation.reconciliationPairs rec]
                <> [ paired rec pair
                   | rec <- touchedByEntries
                   , pair <- Reconciliation.reconciliationPairs rec
                   , let
                        LineId entry _ = Reconciliation.pairLine pair
                   , entry `Set.member` touchedEntries
                   ]
            where
                paired rec pair =
                    PairedLine
                        rec
                        pair
                        (toMoney . Journal.lineAmount . snd <$> Journal.findLineById (Reconciliation.pairLine pair) entries)
                changedIds = Set.fromList (map Reconciliation.reconciliationId changedRecs)
                foundEntries = mapMaybe (`Journal.findEntry` entries) (Set.toList touchedEntries)
                -- 消えた仕訳（下書きの破棄）は、科目も会計日も分からないので、すべての照合を調べる
                isGone = length foundEntries < Set.size touchedEntries
                touchedByEntries =
                    [ rec
                    | not (Set.null touchedEntries)
                    , rec <- Reconciliation.allReconciliations state
                    , Reconciliation.reconciliationId rec `Set.notMember` changedIds
                    , isGone || any (covers rec) foundEntries
                    ]
        covers rec entry =
            containsDay (Reconciliation.reconciliationCoverage rec) (Journal.accountingDate entry)
                && any
                    ((== Reconciliation.reconciliationAccount rec) . Journal.lineAccount)
                    (Journal.journalLines entry)


-- | 報告書の行への寄与のうち、範囲の中の明細のもの。
contributionsInScope :: Reads Source ([(LineId, Money)] -> [(LineId, Money)])
contributionsInScope = reading (Source PartReports (\scope _ -> maybe id within (scopeContributors scope)))
    where
        within wanted
            | Set.null wanted = const []
            | otherwise = filter ((`Set.member` wanted) . fst)


changedReports :: Reads Source [Report.FinalizedReport]
changedReports = scoped PartReports bookReports scopeReports Report.findReport Report.allReports


changedResources :: Reads Source [Asset.EconomicResource]
changedResources = scoped PartAssets bookAssets scopeResources Asset.findResource Asset.allResources


allCloses :: Reads Source [Closing.PeriodClose]
allCloses = Closing.allCloses <$> whole PartClosings bookClosings


allAssessments :: Reads Source [Assessment.Assessment]
allAssessments = Assessment.allAssessments <$> whole PartAssessments bookAssessments


allAccounts :: Reads Source [Account.Account]
allAccounts = Account.findAllAccounts <$> whole PartChart bookChart


allOffices :: Reads Source [Office.Office]
allOffices = Office.findAllOffices <$> whole PartOffices bookOffices


allCounterparties :: Reads Source [Counterparty.Counterparty]
allCounterparties = Counterparty.findAllCounterparties <$> whole PartCounterparties bookCounterparties


allTemplates :: Reads Source [JournalTemplate.JournalTemplate]
allTemplates = JournalTemplate.findAllJournalTemplates <$> whole PartTemplates bookJournalTemplates
