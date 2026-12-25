-- | その期間の配賦を帳簿から組み立てる（設計書 6.24.6、MG14・MG15）。
module Query.AllocationView.Preview
    ( allocationReport
    , allocationPreview
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Data.Map.Strict qualified as Map

import Domain.Book (BookState, bookChart, bookLedger, bookManagement)
import Domain.Book.Account (AccountType (..), Side (..), accountType, findAccount)
import Domain.Ledger.JournalEntry
    ( accountingDate
    , findPostedEntries
    , journalLines
    , lineAccount
    , lineAmount
    , lineSide
    )
import Domain.Management
    ( AllocationLineResult (..)
    , AllocationResult (..)
    , AllocationRule
    , AllocationVersion (..)
    , BasisKind (..)
    , BasisValue (..)
    , allocationEntries
    , allocationId
    , allocationSourceAmount
    , allocationVersionAt
    , calculateAllocation
    , earliestAllocationVersion
    , effectiveTags
    )
import Domain.Management.Tags (PeriodKey, periodKeyEnd, periodKeyOfDay, withoutTax)
import Domain.Shared.Money (minor, toMoney)
import Query.AllocationView.Report
import Query.BudgetVarianceView (normalSideAmount)


{- | 計算済みの配賦結果を、名前と出典を持つ説明にする。
基準値は配賦先で対応付け、見つからなければ出典不明として空にする。
-}
allocationReport
    :: BookState
    -> AllocationRule
    -> AllocationVersion
    -> AllocationResult
    -> [BasisValue]
    -> AllocationReport
allocationReport state rule version result basisValues =
    reportOf state rule version (arPeriod result) (arSourceAmount result) rows []
    where
        rows =
            [ rowOf
                state
                (arSourceAmount result)
                (alTarget line)
                (lookupBasis (alTarget line))
                (Just (alExact line))
                (Just (alRemainderBonus line))
                (Just (alAmount line))
            | line <- arLines result
            ]
        lookupBasis target =
            case filter ((== target) . bvTarget) basisValues of
                basis : _ -> Just basis
                [] -> Nothing


{- | その期間の配賦を帳簿から組み立てる。

記録済みの配賦仕訳があればその金額を、売上高基準なら部門別売上
実績から導出した基準で計算した金額を示す。どちらもなければ
金額を作らず、基準の不足を警告する。
-}
allocationPreview :: BookState -> PeriodKey -> AllocationRule -> AllocationReport
allocationPreview state period rule =
    case recordedAmounts of
        Just (recordedSource, amounts) ->
            reportOf
                state
                rule
                version
                period
                recordedSource
                [ rowOf
                    state
                    recordedSource
                    target
                    Nothing
                    Nothing
                    Nothing
                    (Map.lookup (withoutTax target) amounts)
                | target <- targets
                ]
                (versionWarnings <> [AllocationRecordedWarning])
        Nothing
            | sourceAmount < 0 ->
                emptyReport [AllocationSourceNotPositiveWarning sourceAmount]
            | avBasis version == SalesBasis ->
                case calculateAllocation
                    rule
                    (periodKeyEnd period)
                    period
                    sourceAmount
                    derivedBasis of
                    Right result ->
                        let
                            calculated =
                                allocationReport state rule version result derivedBasis
                        in
                            calculated {
                                alrWarnings =
                                    versionWarnings
                                        <> [AllocationBasisDerivedWarning]
                                        <> [ AllocationSourceNotPositiveWarning sourceAmount
                                           | sourceAmount == 0
                                           ]
                                , alrRows =
                                    [row {alrBasisSource = Nothing} | row <- alrRows calculated]
                                }
                    Left _ -> emptyReport [AllocationBasisMissingWarning targetLabels]
            | otherwise ->
                emptyReport
                    ( [AllocationBasisMissingWarning targetLabels]
                        <> [ AllocationSourceNotPositiveWarning sourceAmount
                           | sourceAmount == 0
                           ]
                    )
    where
        (version, versionWarnings) =
            case allocationVersionAt (periodKeyEnd period) rule of
                Just effective -> (effective, [])
                Nothing ->
                    ( earliestAllocationVersion rule
                    , [AllocationVersionNotEffectiveWarning]
                    )
        targets = case avTargets version of
            target :| rest -> target : rest
        targetLabels = map (tagsLabel state) targets
        emptyReport warnings =
            reportOf
                state
                rule
                version
                period
                sourceAmount
                [ rowOf state sourceAmount target Nothing Nothing Nothing Nothing
                | target <- targets
                ]
                (versionWarnings <> warnings)
        sourceAmount =
            allocationSourceAmount
                (bookLedger state)
                (bookManagement state)
                (allocationId rule)
                version
                period
        derivedBasis =
            [ BasisValue target (fromInteger (salesOf target)) mempty (periodKeyEnd period)
            | target <- targets
            ]
        salesOf target =
            sum
                [ normalSideAmount state line
                | entry <- findPostedEntries (bookLedger state)
                , periodKeyOfDay (accountingDate entry) == period
                , line <- journalLines entry
                , isIncomeLine line
                , withoutTax (effectiveTags (bookManagement state) entry line)
                    == withoutTax target
                ]
        isIncomeLine line =
            maybe False ((== Income) . accountType) $
                findAccount (lineAccount line) (bookChart state)
        recordedAmounts = recorded <$> Map.lookup (allocationId rule, period) (allocationEntries (bookLedger state))
        recorded entry =
            ( sum [minor (toMoney (lineAmount line)) | line <- journalLines entry, lineSide line == Credit]
            , Map.fromListWith
                (+)
                [ (withoutTax (effectiveTags (bookManagement state) entry line), minor (toMoney (lineAmount line)))
                | line <- journalLines entry
                , lineSide line == Debit
                ]
            )
