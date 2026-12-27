{-# LANGUAGE OverloadedRecordDot #-}

-- | 償却仕訳の作成。科目表・会計期間・転記済みの償却を読む。
module Domain.Asset.DepreciationService
    ( runDepreciation
    , schedule
    , chargeOn
    , roundingOn
    , depreciationInput
    , isDepreciationKey
    , depreciationKey
    , missingDepreciation
    , hasPostedDepreciation
    , postedDepreciations
    , validateDepreciationThrough
    )
where

import Control.Monad (foldM)
import Data.Foldable (traverse_)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Asset.Carrying
import Domain.Asset.Depreciation
import Domain.Asset.Recognition
import Domain.Asset.Resource
import Domain.Asset.State
import Domain.Book.Account (Side (..))
import Domain.Period.FiscalYear (PeriodId (..), PeriodLookupResult (..), PeriodStatus (..))
import Domain.Shared.DateRange (DateRange, rangeEnd, rangeStart)
import Domain.Shared.Id
import Domain.Shared.Money
import Domain.Shared.Month (monthEnd, monthStart)
import Domain.Shared.Ref (EntityRef (..))
import Domain.Shared.Validation

import Domain.Decision qualified as Decision
import Domain.Ledger.Journal qualified as Journal
import Domain.Policy qualified as Policy


runDepreciation
    :: AssetContext
    -> AssetState
    -> PeriodId
    -> Day
    -> Map ResourceId (Decision.DecisionId, Journal.EntryId)
    -> Bool
    -> Either [AssetError] [AssetEffect]
runDepreciation context state period date ids post = do
    _ <-
        toEither
            ( validateOpen posting date
                *> check
                    (Journal.findPeriodOf posting date == InPeriod period Open)
                    (WrongDepreciationPeriod period date)
            )
    snd <$> foldM plan (context, []) due
    where
        posting = Decision.decisionPostingContext (assetDecisionContext context)
        policies = Decision.decisionPolicies (assetDecisionContext context)
        due =
            [ (i, accounts, amount, calculation)
            | valuation <- assetValuations state
            , let
                i = valuation.valuedResource
            , let
                accounts = valuation.assetAccounts
            , Just resource <- [findResource i state]
            , Just (amount, calculation) <- [chargeOn context (roundingOn policies date) date resource valuation]
            ]
        plan current@(working, events) (i, accounts, amount, calculation)
            | any
                ((== Just key) . Journal.postingKey)
                (Journal.findDraftEntries ledger <> Journal.findActiveEntries ledger) =
                Right current
            | otherwise = do
                (decision, entry) <- maybe (Left [MissingDepreciationIds i]) Right (Map.lookup i ids)
                input <- depreciationInput i accounts date amount calculation
                extra <-
                    assetDecide
                        working
                        state
                        ( Decision.RecordDecision
                            decision
                            input
                            (Just (Decision.JournalTarget entry Journal.ClosingAdjustment "固定資産の減価償却" post (Just key) [] Nothing))
                        )
                pure (foldl' applyEffect working extra, events <> extra)
            where
                ledger = Decision.decisionLedger (assetDecisionContext working)
                key = depreciationKey i period


{- | その日の月の償却額と、計算の過程。転記済みの月と、償却のない月は 'Nothing'。

今回の月だけは、月末ではなく実際に償却する日の方針の端数処理（@rounding@）に従う。判断に記録する版と一致させる。
-}
chargeOn
    :: AssetContext
    -> RoundingMethod
    -> Day
    -> EconomicResource
    -> AssetValuation
    -> Maybe (Money, Decision.Calculation)
chargeOn context rounding date resource valuation = do
    charge <- find ((== month) . chargeMonth) (scheduleWith basisOnDate resource valuation)
    calculation <- chargeCalculation charge
    if minor (chargeAmount charge) > 0 then Just (chargeAmount charge, calculation) else Nothing
    where
        month = monthStart date
        basis =
            chargeBasis
                (Decision.decisionPolicies (assetDecisionContext context))
                (Decision.decisionLedger (assetDecisionContext context))
                (resourceId resource)
        basisOnDate = basis {roundingIn = \m -> if m == month then rounding else roundingIn basis m}


depreciationInput
    :: ResourceId
    -> AssetAccounts
    -> Day
    -> Money
    -> Decision.Calculation
    -> Either [AssetError] Decision.DecisionInput
depreciationInput i (AssetAccounts _ accumulated expense) date amount calculation = do
    debit <- assetLine expense Debit i (minor amount)
    credit <- assetLine accumulated Credit i (minor amount)
    pure
        ( systemDecision
            (RefResource i :| [])
            Decision.Measurement
            Policy.Depreciate
            (Decision.Postings (debit :| [credit]) Nothing)
            Nothing
            date
        ) {
            Decision.inputCalculation = Just calculation
            }


-- | 償却の予定。転記済みの月は転記した額、残りの月は月末の日に適用される方針の端数処理で計算する。
schedule
    :: Policy.PolicyState -> Journal.LedgerState -> EconomicResource -> AssetValuation -> [ScheduledCharge]
schedule policies ledger resource = scheduleWith (chargeBasis policies ledger (resourceId resource)) resource


chargeBasis :: Policy.PolicyState -> Journal.LedgerState -> ResourceId -> ChargeBasis
chargeBasis policies ledger i =
    ChargeBasis {
        roundingIn = roundingOn policies . monthEnd
        , postedIn =
            Map.fromListWith
                (+)
                [ (monthStart (Journal.accountingDate entry), minor (toMoney (Journal.lineAmount line)))
                | entry <- postedDepreciations i ledger
                , line <- Journal.journalLines entry
                , Journal.lineSide line == Credit
                ]
        }


roundingOn :: Policy.PolicyState -> Day -> RoundingMethod
roundingOn policies day = Policy.policyRounding (Policy.contentInForce day policies)


depreciationKey :: ResourceId -> PeriodId -> Journal.PostingKey
depreciationKey (Id uuid) (PeriodId period) =
    Journal.PostingKey ("adj:dep:" <> UUID.toText uuid <> ":" <> period)


-- | 償却の転記キーか。どの資産の、いつの分かは問わない。
isDepreciationKey :: Journal.PostingKey -> Bool
isDepreciationKey (Journal.PostingKey key) = "adj:dep:" `T.isPrefixOf` key


missingDepreciation
    :: (Day -> PeriodLookupResult)
    -> DateRange
    -> Policy.PolicyState
    -> Journal.LedgerState
    -> AssetState
    -> [ResourceId]
missingDepreciation periodOf range policies ledger state =
    [ i
    | valuation <- assetValuations state
    , let
        i = valuation.valuedResource
    , Just resource <- [findResource i state]
    , let
        posted = Set.fromList (map Journal.postingKey (postedDepreciations i ledger))
    , any (unposted posted i) (schedule policies ledger resource valuation)
    ]
    where
        unposted posted i charge =
            chargeMonth charge >= monthStart (rangeStart range)
                && chargeMonth charge <= rangeEnd range
                && minor (chargeAmount charge) > 0
                && case periodOf (chargeMonth charge) of
                    InPeriod period _ -> Set.notMember (Just (depreciationKey i period)) posted
                    NoFiscalYear -> True


-- | 会計期間の償却を計上した有効な仕訳があるか。
hasPostedDepreciation :: ResourceId -> PeriodId -> Journal.LedgerState -> Bool
hasPostedDepreciation i period =
    any ((== Just (depreciationKey i period)) . Journal.postingKey) . postedDepreciations i


postedDepreciations :: ResourceId -> Journal.LedgerState -> [Journal.JournalEntry]
postedDepreciations (Id uuid) ledger =
    [ entry
    | entry <- Journal.findActiveEntries ledger
    , Just (Journal.PostingKey key) <- [Journal.postingKey entry]
    , ("adj:dep:" <> UUID.toText uuid <> ":") `T.isPrefixOf` key
    ]


validateDepreciationThrough
    :: Journal.PostingContext
    -> Policy.PolicyState
    -> Journal.LedgerState
    -> EconomicResource
    -> AssetValuation
    -> Day
    -> Validation [AssetError] ()
validateDepreciationThrough posting policies ledger resource valuation date =
    traverse_
        assertPosted
        [ chargeMonth charge
        | charge <- schedule policies ledger resource valuation
        , chargeMonth charge <= monthStart date
        , minor (chargeAmount charge) > 0
        ]
    where
        i = resourceId resource
        posted = Set.fromList (map Journal.postingKey (postedDepreciations i ledger))
        assertPosted month = case Journal.findPeriodOf posting month of
            InPeriod period _ -> check (Set.member (Just (depreciationKey i period)) posted) (DepreciationNotPosted i period)
            NoFiscalYear -> failure [AssetPeriodNotOpen month]
