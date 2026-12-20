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
import Query.Traceability (TraceProjection)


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
    ThisMonth -> monthScope today
    LastMonth -> monthScope (addDays (-1) (monthStart today))
    ThisYear ->
        let
            (year, _, _) = toGregorian today
        in
            emptyExportScope {
                scopeFrom = Just (fromGregorian year 1 1)
                , scopeTo = Just (fromGregorian year 12 31)
                }
    where
        monthStart day =
            let
                (year, month, _) = toGregorian day
            in
                fromGregorian year month 1
        monthScope day =
            let
                start = monthStart day
                (year, month, _) = toGregorian start
                nextMonth =
                    if month == 12
                        then fromGregorian (year + 1) 1 1
                        else fromGregorian year (month + 1) 1
            in
                emptyExportScope {
                    scopeFrom = Just start
                    , scopeTo = Just (addDays (-1) nextMonth)
                    }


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
    ForReport -> reportExport ExportCsv scope Nothing bookState
    ForOtherSystem -> hledgerExport scope bookState
    where
        scope = scopeFor today (wzPeriod state)
