{-# LANGUAGE OverloadedRecordDot #-}

{- | 受け取った資産の記録の、やり直し（eyrie の設計書 8.4「固定資産の見積りの変更・処分と償却」）。

評価・見積り・処分は、判断と一緒に記録する。判断の提案と確定は判断として確かめるので、ここでは、資産の規則から決まる内容と、
一緒に記録した判断の内容が一致することを確かめる。帳簿価額は当てる時点の仕訳帳から求めるので、もとにした償却や取得原価が
並行して変わっていれば一致せず、断る。
-}
module Domain.Asset.Receipt
    ( receive
    , receiveDepreciation
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Data.List.NonEmpty qualified as NE

import Domain.Asset.Carrying
import Domain.Asset.DepreciationService
import Domain.Asset.DisposalService
import Domain.Asset.Recognition
import Domain.Asset.Resource
import Domain.Asset.State
import Domain.Asset.ValuationService
import Domain.Period.FiscalYear (PeriodId, PeriodLookupResult (..))
import Domain.Shared.Money
import Domain.Shared.Ref (EntityRef (..))
import Domain.Shared.Validation

import Domain.Decision qualified as Decision
import Domain.Ledger.Journal qualified as Journal


-- | 判断と一緒に記録する資産の記録。@decidedHere@ は、その判断を同じ記録の中で確定したか。
receive
    :: AssetContext
    -> (Decision.DecisionId -> Bool)
    -> AssetEvent
    -> AssetState
    -> Either [AssetError] [AssetEffect]
receive context decidedHere event state = case event of
    AssetValuationEstablished recorded -> do
        let
            opening = NE.last recorded.estimates
        (version, valuation) <-
            openingValuation
                context
                recorded.valuedResource
                recorded.capitalization
                opening.estimateKey
                recorded.assetAccounts
                recorded.acquisitionCost
                opening.estimateTerms
                state
        matching version.estimateKey (estimateDecisionInput recorded.valuedResource version False)
        pure (assetChanged (AssetValuationEstablished valuation))
    AssetEstimateRevised i recorded -> do
        (version, previous) <-
            revisedEstimate context i recorded.estimateKey recorded.effectiveFrom recorded.estimateTerms state
        matching version.estimateKey (estimateDecisionInput i version True)
        case Decision.decisionStatus <$> Decision.findDecision previous (assetDecisions context) of
            Just (Decision.Superseded new _) | new == version.estimateKey -> Right ()
            _ -> mismatch version.estimateKey
        pure (assetChanged (AssetEstimateRevised i version))
    AssetDisposed i recorded@(Disposal date fact decision entry proceeds reason) -> do
        valuation <- requireActiveValuation i state
        written <- maybe (mismatch decision) Right (postingsOf decision)
        let
            before = beforePosting entry context
            (_, accumulated) = assetBalances valuation (Decision.decisionLedger (assetDecisionContext before)) date
            accounts = disposalAccountsIn valuation.assetAccounts (minor proceeds) accumulated written
        lines' <- disposalPostings before i fact date proceeds accounts state
        matching decision (const (disposalDecisionInput i fact date lines' (Just reason)))
        if isPostedBy decision entry
            then pure (assetChanged (AssetDisposed i recorded))
            else mismatch decision
    _ -> Right []
    where
        mismatch decision = Left [AssetDecisionMismatch decision]
        inputOf decision = Decision.decisionInput <$> Decision.findDecision decision (assetDecisions context)
        -- 理由は人が書くので、記録されたものを使う
        matching decision expected = case inputOf decision of
            Just input
                | decidedHere decision && input == expected (Decision.inputReason input) -> Right ()
            _ -> mismatch decision
        isPostedBy decision entry =
            maybe
                False
                ( \e ->
                    decision `elem` Journal.originDecisions (Journal.origin e)
                        && Journal.entryKind e == Journal.ClosingAdjustment
                )
                (Journal.findEntry entry (Decision.decisionLedger (assetDecisionContext context)))
        postingsOf decision =
            inputOf decision >>= \input -> case Decision.inputOutcome input of
                Decision.Postings lines' _ -> Just lines'
                Decision.NoPosting _ -> Nothing


-- | その仕訳を記録する前の仕訳帳で見る。処分の仕訳は、自分が落とす帳簿価額に含めない。
beforePosting :: Journal.EntryId -> AssetContext -> AssetContext
beforePosting entry context =
    context {
        assetDecisionContext =
            decisions {
                Decision.decisionLedger = Journal.withoutPostings (== entry) (Decision.decisionLedger decisions)
                }
        }
    where
        decisions = assetDecisionContext context


{- | 償却の判断を、その日の方針の端数処理で計算し直す。資産と会計期間を返す。

方針の版が記録したときと違えば、確定のときに断る。見積りが並行して変わっていれば金額か計算の過程が変わり、一致しないので断る。
-}
receiveDepreciation
    :: AssetContext
    -> Decision.AccountingDecision
    -> AssetState
    -> Either [AssetError] (ResourceId, PeriodId)
receiveDepreciation context decision state = do
    i <- case Decision.inputSubjects input of
        RefResource i :| [] -> Right i
        _ -> mismatch
    resource <- requireResource i state
    valuation <- maybe (Left [ValuationNotFound i]) Right (findValuation i state)
    _ <- toEither (validateOpen posting date)
    period <- case Journal.findPeriodOf posting date of
        InPeriod period _ -> Right period
        NoFiscalYear -> Left [AssetPeriodNotOpen date]
    (amount, calculation) <- maybe mismatch Right (chargeOn context rounding date resource valuation)
    expected <- depreciationInput i valuation.assetAccounts date amount calculation
    if input == expected then Right (i, period) else mismatch
    where
        input = Decision.decisionInput decision
        date = Decision.inputEffectiveOn input
        decisions = assetDecisionContext context
        posting = Decision.decisionPostingContext decisions
        rounding = roundingOn (Decision.decisionPolicies decisions) date
        mismatch :: Either [AssetError] a
        mismatch = Left [AssetDecisionMismatch (Decision.decisionId decision)]
