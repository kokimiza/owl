{- | コントローラー：出力ウィザード（提出先・目的・期間・範囲・欠落・保存場所の確認）。

目的ごとに既存の出力（専門家資料・税務調査向け完全版・仕訳帳・確定報告・
hledger）へ振り分け、期間の選択を対象範囲に変える。業務規則は持たない。
-}
module Interface.Controller.Export.Wizard
    ( ExportPurpose (..)
    , ExportPeriodChoice (..)
    , WizardState (..)
    , WizardKey (..)
    , defaultWizard
    , wizardRowCount
    , moveWizardRow
    , cyclePurpose
    , cyclePeriod
    , scopeFor
    , wizardDocument
    )
where

import Data.Time.Calendar (Day, addDays, fromGregorian, toGregorian)

import Domain.Book (BookState)
import Domain.Shared.Month (monthEnd, monthStart)
import Query.Export
    ( ExportDocument
    , ExportError
    , ExportFormat (..)
    , ExportScope (..)
    , advisorExport
    , emptyExportScope
    , hledgerExport
    , inspectionExport
    , journalExport
    , reportExport
    )
import Query.ReportBreakdowns (noBreakdowns)
import Query.Traceability (TraceProjection, projectionBreakdowns)


data ExportPurpose
    = ForAdvisor
    | ForInspection
    | ForInternal
    | ForReport
    | ForOtherSystem
    deriving stock (Bounded, Enum, Eq, Ord, Show)


data ExportPeriodChoice
    = AllPeriod
    | ThisMonth
    | LastMonth
    | ThisYear
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 選んでいる目的・期間と、カーソルのある行（0=目的、1=期間、2=保存場所、3=確認）。
data WizardState = WizardState {
    wzPurpose :: ExportPurpose
    , wzPeriod :: ExportPeriodChoice
    , wzRow :: Int
    }
    deriving stock (Eq, Show)


data WizardKey
    = WizardPrevious
    | WizardNext
    | WizardValuePrevious
    | WizardValueNext
    | WizardConfirm
    | WizardOpenMaster
    | WizardHelp
    | WizardClose
    | WizardQuit
    deriving stock (Bounded, Enum, Eq, Ord, Show)


defaultWizard :: WizardState
defaultWizard = WizardState ForAdvisor AllPeriod 0


wizardRowCount :: Int
wizardRowCount = 4


moveWizardRow :: Int -> WizardState -> WizardState
moveWizardRow delta state =
    state {wzRow = max 0 (min (wizardRowCount - 1) (wzRow state + delta))}


cyclePurpose :: Int -> WizardState -> WizardState
cyclePurpose delta state =
    state {wzPurpose = cycleEnum delta (wzPurpose state)}


cyclePeriod :: Int -> WizardState -> WizardState
cyclePeriod delta state =
    state {wzPeriod = cycleEnum delta (wzPeriod state)}


cycleEnum :: (Bounded a, Enum a) => Int -> a -> a
cycleEnum delta value =
    toEnum ((fromEnum value + delta) `mod` (fromEnum (maxBound `asTypeOf` value) + 1))


scopeFor :: Day -> ExportPeriodChoice -> ExportScope
scopeFor today = \case
    AllPeriod -> emptyExportScope
    ThisMonth -> between (monthStart today) (monthEnd today)
    LastMonth ->
        let
            before = addDays (-1) (monthStart today)
        in
            between (monthStart before) before
    ThisYear ->
        let
            (year, _, _) = toGregorian today
        in
            between (fromGregorian year 1 1) (fromGregorian year 12 31)
    where
        between start end = emptyExportScope {scopeFrom = Just start, scopeTo = Just end}


wizardDocument
    :: WizardState
    -> Day
    -> Maybe TraceProjection
    -> BookState
    -> Either ExportError ExportDocument
wizardDocument state today projection bookState = case wzPurpose state of
    ForAdvisor -> advisorExport ExportCsv scope Nothing bookState
    ForInspection -> case projection of
        Just projection' -> inspectionExport ExportText scope bookState projection'
        Nothing -> journalExport ExportCsv scope bookState
    ForInternal -> journalExport ExportCsv scope bookState
    ForReport ->
        reportExport (maybe noBreakdowns projectionBreakdowns projection) ExportCsv scope Nothing bookState
    ForOtherSystem -> hledgerExport scope bookState
    where
        scope = scopeFor today (wzPeriod state)
