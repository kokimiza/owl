{-# LANGUAGE OverloadedRecordDot #-}

-- | 資産の評価の開始と見積りの改訂の判断。科目表・会計期間・転記済みの償却を読む。
module Domain.Asset.ValuationService
    ( establishValuation
    , reviseEstimate
    , openingValuation
    , revisedEstimate
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe, isJust)
import Data.Time.Calendar (Day, addDays)

import Data.List.NonEmpty qualified as NE

import Domain.Asset.Carrying
import Domain.Asset.Depreciation
import Domain.Asset.DepreciationService
import Domain.Asset.Recognition
import Domain.Asset.Resource
import Domain.Asset.State
import Domain.Shared.Money
import Domain.Shared.Month (monthStart)
import Domain.Shared.Reason (Reason)
import Domain.Shared.Validation

import Domain.Decision qualified as Decision
import Domain.Ledger.Journal qualified as Journal


-- | 評価を始める。認識の判断と最初の見積りを一つの判断として記録する。
establishValuation
    :: AssetContext
    -> ResourceId
    -> Decision.DecisionId
    -> Decision.DecisionId
    -> AssetAccounts
    -> Money
    -> EstimateInput
    -> Reason
    -> AssetState
    -> Either [AssetError] [AssetEffect]
establishValuation context i recognition estimate accounts cost assumptions reason state = do
    (version, valuation) <-
        openingValuation context i recognition estimate accounts cost assumptions state
    events <- recordEstimate context state i version Nothing reason
    pure (events <> assetChanged (AssetValuationEstablished valuation))


-- | 最初の見積りの版と、それで始まる評価。
openingValuation
    :: AssetContext
    -> ResourceId
    -> Decision.DecisionId
    -> Decision.DecisionId
    -> AssetAccounts
    -> Money
    -> EstimateInput
    -> AssetState
    -> Either [AssetError] (EstimateVersion, AssetValuation)
openingValuation context i recognition estimate accounts cost assumptions state = do
    resource <- requireResource i state
    let
        version = EstimateVersion cost estimate (acquiredOn (resourceInput resource)) assumptions
    ( version
        , AssetValuation {
            valuedResource = i
            , capitalization = recognition
            , assetAccounts = accounts
            , acquisitionCost = cost
            , estimates = version :| []
            , disposal = Nothing
            }
        )
        <$ toEither
            ( check (not (isJust (findValuation i state))) (ValuationAlreadyExists i)
                *> validateAssetAccounts (assetOccasion context) posting accounts
                *> validateRecognition context resource recognition accounts cost
                *> validateEstimate cost assumptions
            )
    where
        posting = Decision.decisionPostingContext (assetDecisionContext context)


{- | 見積りを改める。前の版は残し、以後の月だけに当てる。
帳簿価額を新しい基礎にするので、前の月までの償却を転記してからでなければ改めない。残したまま改めると、
その月の分だけ基礎が大きくなり、償却の合計が取得原価を超える（AS4）。
-}
reviseEstimate
    :: AssetContext
    -> ResourceId
    -> Decision.DecisionId
    -> Day
    -> EstimateInput
    -> Reason
    -> AssetState
    -> Either [AssetError] [AssetEffect]
reviseEstimate context i estimate date assumptions reason state = do
    (version, previous) <- revisedEstimate context i estimate date assumptions state
    events <- recordEstimate context state i version (Just previous) reason
    pure (events <> assetChanged (AssetEstimateRevised i version))


-- | 改めた見積りの版と、改める前の見積りの判断。
revisedEstimate
    :: AssetContext
    -> ResourceId
    -> Decision.DecisionId
    -> Day
    -> EstimateInput
    -> AssetState
    -> Either [AssetError] (EstimateVersion, Decision.DecisionId)
revisedEstimate context i estimate date assumptions state = do
    resource <- requireResource i state
    valuation <- requireActiveValuation i state
    let
        latest = NE.head valuation.estimates
    let
        postedBase = carryingAmount valuation ledger date
    (EstimateVersion postedBase estimate date assumptions, estimateDecision latest)
        <$ toEither
            ( check
                ( monthStart date > monthStart (estimateEffectiveFrom latest)
                    && date >= fromMaybe (acquiredOn (resourceInput resource)) (availableOn (resourceInput resource))
                )
                (InvalidEstimateDate date)
                *> validateOpen posting date
                *> check
                    ( not
                        (any ((== monthStart date) . monthStart . Journal.accountingDate) (postedDepreciations i ledger))
                    )
                    (InvalidEstimateDate date)
                *> validateDepreciationThrough
                    posting
                    (Decision.decisionPolicies (assetDecisionContext context))
                    ledger
                    resource
                    valuation
                    (addDays (-1) (monthStart date))
                *> validateEstimate postedBase assumptions
            )
    where
        posting = Decision.decisionPostingContext (assetDecisionContext context)
        ledger = Decision.decisionLedger (assetDecisionContext context)
