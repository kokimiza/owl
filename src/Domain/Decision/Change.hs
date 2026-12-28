{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | 変更区分（訂正・見積りの変更・方針の変更）と、期間別の影響額の検証（C1〜C6、RS1〜RS3）。
module Domain.Decision.Change
    ( validateRevision
    , validateChange
    , validateErrorAssessments
    , validatePeriodEffects
    )
where

import Data.Foldable (toList, traverse_)
import Data.Maybe (isJust, isNothing)

import Data.Map.Strict qualified as Map

import Domain.Book.Account (Side (..))
import Domain.Decision.Context
import Domain.Decision.Record
import Domain.Shared.Change (ChangeCategory (..))
import Domain.Shared.Id
import Domain.Shared.Money (Money (..), toMoney)
import Domain.Shared.Validation

import Domain.Book.Account qualified as Account
import Domain.Ledger.Journal qualified as Journal
import Domain.Period.FiscalYear qualified as Year


{- | 改訂には変更区分が要り（C1）、見積りの変更で改訂できるのは見積り・測定の判断だけ（C5）。
区分は利用者が選び、事実の改訂の種類などから推定しない（C6）。
-}
validateRevision :: DecisionKind -> Maybe ChangeCategory -> Validation [DecisionError] ()
validateRevision previous = \case
    Nothing -> failure [ChangeCategoryRequired]
    Just EstimateChange -> check (previous `elem` [Estimate, Measurement]) (EstimateChangeOnKind previous)
    Just _ -> ok ()


{- | 変更区分と記録の内容の矛盾（C2〜C4）。訂正・差額修正には区分が要る。
誤謬の訂正は確定した誤謬の評価を参照し、方針の変更は判断に適用される版を指す。
-}
validateChange
    :: DecisionContext -> DecisionInput -> Maybe PolicyRef -> Validation [DecisionError] ()
validateChange context input applied = case inputChange input of
    Nothing -> check (not amending) ChangeCategoryRequired
    Just (ErrorCorrection _) -> validateErrorAssessments context input
    Just (PolicyChange version) -> check (Just version == applied) (PolicyChangeMismatch version applied)
    Just _ -> ok ()
    where
        amending = case inputOutcome input of
            Postings _ (Just _) -> True
            _ -> False


-- | 誤謬の訂正が参照する評価は、確定した誤謬の評価である（C3）。
validateErrorAssessments :: DecisionContext -> DecisionInput -> Validation [DecisionError] ()
validateErrorAssessments context input = case inputChange input of
    Just (ErrorCorrection assessments) ->
        traverse_
            (\i -> check (isConfirmedErrorAssessment context i) (ErrorAssessmentUnavailable i))
            assessments
    _ -> ok ()


{- | 期間別影響額（6.17.8）。誤謬の訂正か方針の変更にだけ付け、判断の年度より前の既知の年度に帰属させる。
年度ごとに借方と貸方が一致し（RS1）、資産・負債の科目ごとの累計が当期の仕訳の影響と一致し（RS2）、
実務上算定できない年度より前の影響を持たない（RS3）。
-}
validatePeriodEffects :: DecisionContext -> DecisionInput -> Validation [DecisionError] ()
validatePeriodEffects context input
    | null effects && isNothing (inputImpracticable input) = ok ()
    | otherwise =
        check restating PeriodEffectsWithoutRestatement
            *> traverse_ priorYear (map effectYear effects <> foldMap (pure . fst) (inputImpracticable input))
            *> traverse_ knownAccount (Map.keys byAccount)
            *> traverse_ balanced (Map.toList (totals effectYear))
            *> traverse_ agrees (filter isBalanceSheet (Map.keys (Map.union byAccount postingEffects)))
            *> traverse_ notBeforeImpracticable effects
    where
        effects = inputPeriodEffects input
        restating = case inputChange input of
            Just (ErrorCorrection _) -> True
            Just (PolicyChange _) -> True
            _ -> False
        yearIndex = Map.fromList [(Year.fiscalYearId y, y) | y <- Year.fiscalYears (decisionYears context)]
        startOf i = Year.yearStart <$> Map.lookup i yearIndex
        priorYear i = case Map.lookup i yearIndex of
            Nothing -> failure [UnknownEffectYear i]
            Just y -> check (Year.yearEnd y < inputEffectiveOn input) (EffectYearNotPrior i)
        chart = Journal.chart (decisionPostingContext context)
        accountTypeOf a = Account.accountType <$> Account.findAccount a chart
        knownAccount a = check (isJust (accountTypeOf a)) (UnknownEffectAccount a)
        isBalanceSheet a = accountTypeOf a `elem` [Just Account.Asset, Just Account.Liability]
        totals :: Ord k => (PeriodEffect -> k) -> Map.Map k Integer
        totals key = Map.fromListWith (+) [(key e, minor (effectAmount e)) | e <- effects]
        byAccount = totals effectAccount
        balanced (year, total) = check (total == 0) (UnbalancedPeriodEffects year)
        postingEffects = case inputOutcome input of
            Postings ls _ ->
                Map.fromListWith
                    (+)
                    [ (Journal.liAccount l, if Journal.liSide l == Debit then n else negate n)
                    | l <- toList ls
                    , let
                        n = minor (toMoney (Journal.liAmount l))
                    ]
            NoPosting _ -> Map.empty
        agrees a =
            check
                (Map.findWithDefault 0 a byAccount == Map.findWithDefault 0 a postingEffects)
                (PeriodEffectsDisagreeWithPostings a)
        notBeforeImpracticable e = case (inputImpracticable input >>= startOf . fst, startOf (effectYear e)) of
            (Just limitStart, Just start) | start < limitStart -> failure [EffectBeforeImpracticable (effectYear e)]
            _ -> ok ()
