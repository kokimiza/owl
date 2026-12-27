{- | 確定した報告書と、今の帳簿の金額の違い（設計書 6.12.6）。

報告書は確定した時点の記録の写しなので、後の記録で変わらない（RV1）。違いは誤りとは限らず、知らせるだけにする。
-}
module Domain.Reporting.DriftService
    ( comparableReports
    , driftedReports
    )
where

import Data.Map.Strict (Map)
import Data.Maybe (isNothing, mapMaybe)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book.Account (AccountId, ChartState, Side (..), findAccount)
import Domain.Ledger.Journal (LedgerState)
import Domain.Period.FiscalYear (FiscalYearState)
import Domain.Reporting.Edition
import Domain.Reporting.Error (ReportLine)
import Domain.Reporting.Figure
import Domain.Reporting.State
import Domain.Reporting.Statement
import Domain.Shared.DateRange
import Domain.Shared.Money (minor, toMoney)

import Domain.Ledger.Journal qualified as Journal


{- | @range@ の日を対象に含む報告書のうち、今の帳簿と比べるもの。差し替えた版と、修正した版がある元の版は、後の版が
代わりになるので除く。修正した版は、金額に判断の影響額を加えていて帳簿からは計算できないので除く。
-}
comparableReports :: DateRange -> ReportState -> [FinalizedReport]
comparableReports range state =
    [ saved
    | saved <- reports
    , isNothing (amendedTarget (lineageOf saved))
    , finalizedId saved `Set.notMember` superseded
    , covers (reportRange (finalizedSpec saved))
    ]
    where
        reports = allReports state
        lineageOf = reportLineage . finalizedEdition
        superseded = Set.fromList (mapMaybe (earlierEdition . lineageOf) reports)
        earlierEdition lineage = case lineage of
            Replaces target _ -> Just target
            _ -> amendedTarget lineage
        covers = \case
            AsOfDay end -> rangeStart range <= end
            During covered -> rangeStart range <= rangeEnd covered && rangeStart covered <= rangeEnd range


{- | 今の帳簿で同じ範囲を計算すると、金額が違う報告書。科目の名前・コード・上位の科目だけの変更は、違いに数えない。
台帳は一度だけ読み、報告書ごとには科目と日で合計した額を使う（毎月の締めで報告書は増え続ける）。
-}
driftedReports
    :: ChartState -> LedgerState -> FiscalYearState -> [FinalizedReport] -> [FinalizedReport]
driftedReports chart ledger years = filter drifted
    where
        totals = dailyTotals ledger
        drifted saved =
            currentAmounts chart years totals (finalizedSpec saved)
                /= Just (frozenAmounts (reportKind (finalizedSpec saved)) (finalizedStatement saved))


-- | 借方と貸方の合計。
data Amounts = Amounts !Integer !Integer
    deriving stock Eq


plus :: Amounts -> Amounts -> Amounts
plus (Amounts d c) (Amounts d' c') = Amounts (d + d') (c + c')


-- | 転記した明細の、科目と日ごとの合計。
dailyTotals :: LedgerState -> Map (AccountId, Day) Amounts
dailyTotals ledger =
    Map.fromListWith
        plus
        [ ((Journal.lineAccount line, Journal.accountingDate entry), amountsOf line)
        | entry <- Journal.findPostedEntries ledger
        , line <- Journal.journalLines entry
        ]
    where
        amountsOf line = case (Journal.lineSide line, minor (toMoney (Journal.lineAmount line))) of
            (Debit, value) -> Amounts value 0
            (Credit, value) -> Amounts 0 value


-- | 今の帳簿での、行に直接寄与する金額。同じ範囲の報告書を今は作れないなら 'Nothing'。
currentAmounts
    :: ChartState
    -> FiscalYearState
    -> Map (AccountId, Day) Amounts
    -> ReportSpec
    -> Maybe (Map ReportLine Amounts)
currentAmounts chart years totals spec = case reportLines (reportKind spec) (reportRange spec) years of
    Left _ -> Nothing
    Right linesOf ->
        Just . shownAmounts (reportKind spec) $
            [ (line, amounts)
            | ((account, day), amounts) <- Map.toList totals
            , rangeIncludes (reportRange spec) day
            , Just found <- [findAccount account chart]
            , line <- linesOf found day
            ]


-- | 確定した報告書の、行に直接寄与する金額。行の金額から、下の行の分を除く。
frozenAmounts :: ReportKind -> Statement -> Map ReportLine Amounts
frozenAmounts kind statement =
    shownAmounts
        kind
        [ (figureLine figure, foldl' without (amountsOf figure) (map amountsOf (figureChildren figure)))
        | figure <- concatMap figureWithDescendants (statementFigures statement)
        ]
    where
        amountsOf figure = Amounts (minor (figureDebit figure)) (minor (figureCredit figure))
        without (Amounts d c) (Amounts d' c') = Amounts (d - d') (c - c')


-- | 報告書が示す金額：試算表は借方と貸方の合計、ほかは差引き。0 の行は、行がないのと同じに扱う。
shownAmounts :: ReportKind -> [(ReportLine, Amounts)] -> Map ReportLine Amounts
shownAmounts kind = Map.filter (/= Amounts 0 0) . Map.map shown . Map.fromListWith plus
    where
        shown amounts@(Amounts debit credit) = case kind of
            TrialBalance -> amounts
            _ -> Amounts (debit - credit) 0
