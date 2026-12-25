{-# LANGUAGE OverloadedRecordDot #-}

-- | 償却仕訳の作成。科目表・会計期間・転記済みの償却を読む。
module Domain.Asset.DepreciationService
    ( runDepreciation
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
import Domain.Shared.Month (monthStart)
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
        due =
            [ (i, accounts, charge)
            | valuation <- assetValuations state
            , let
                i = valuation.valuedResource
            , let
                accounts = valuation.assetAccounts
            , Just resource <- [findResource i state]
            , Just charge <- [find ((== monthStart date) . chargeMonth) (schedule resource valuation)]
            , minor (chargeAmount charge) > 0
            ]
        plan current@(working, events) (i, AssetAccounts _ accumulated expense, charge)
            | any
                ((== Just key) . Journal.postingKey)
                (Journal.findDraftEntries ledger <> Journal.findActiveEntries ledger) =
                Right current
            | otherwise = do
                (decision, entry) <- maybe (Left [MissingDepreciationIds i]) Right (Map.lookup i ids)
                debit <- assetLine expense Debit i (minor (chargeAmount charge))
                credit <- assetLine accumulated Credit i (minor (chargeAmount charge))
                let
                    input =
                        ( systemDecision
                            (RefResource i :| [])
                            Decision.Measurement
                            Policy.Depreciate
                            (Decision.Postings (debit :| [credit]) Nothing)
                            Nothing
                            date
                        ) {
                            Decision.inputCalculation = Just (chargeCalculation charge)
                            }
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


depreciationKey :: ResourceId -> PeriodId -> Journal.PostingKey
depreciationKey (Id uuid) (PeriodId period) =
    Journal.PostingKey ("adj:dep:" <> UUID.toText uuid <> ":" <> period)


missingDepreciation
    :: (Day -> PeriodLookupResult) -> DateRange -> Journal.LedgerState -> AssetState -> [ResourceId]
missingDepreciation periodOf range ledger state =
    [ i
    | valuation <- assetValuations state
    , let
        i = valuation.valuedResource
    , Just resource <- [findResource i state]
    , let
        posted = Set.fromList (map Journal.postingKey (postedDepreciations i ledger))
    , any (unposted posted i) (schedule resource valuation)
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
    -> Journal.LedgerState
    -> EconomicResource
    -> AssetValuation
    -> Day
    -> Validation [AssetError] ()
validateDepreciationThrough posting ledger resource valuation date =
    traverse_
        assertPosted
        [ chargeMonth charge
        | charge <- schedule resource valuation
        , chargeMonth charge <= monthStart date
        , minor (chargeAmount charge) > 0
        ]
    where
        i = resourceId resource
        posted = Set.fromList (map Journal.postingKey (postedDepreciations i ledger))
        assertPosted month = case Journal.findPeriodOf posting month of
            InPeriod period _ -> check (Set.member (Just (depreciationKey i period)) posted) (DepreciationNotPosted i period)
            NoFiscalYear -> failure [AssetPeriodNotOpen month]
