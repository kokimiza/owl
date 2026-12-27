{-# LANGUAGE OverloadedRecordDot #-}

-- | 資産の処分の判断と、その仕訳。
module Domain.Asset.DisposalService
    ( disposeAsset
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (Day)

import Domain.Asset.Carrying
import Domain.Asset.DepreciationService
import Domain.Asset.Recognition
import Domain.Asset.Resource
import Domain.Asset.State
import Domain.Fact (FactId)
import Domain.Shared.Money
import Domain.Shared.Reason (Reason)
import Domain.Shared.Ref (EntityRef (..))
import Domain.Shared.Validation

import Domain.Decision qualified as Decision
import Domain.Fact qualified as Fact
import Domain.Ledger.Journal qualified as Journal
import Domain.Policy qualified as Policy


-- | 売却・除却。償却が処分の日まで済んでいることを確かめ、簿価を落とす仕訳を作る。
disposeAsset
    :: AssetContext
    -> ResourceId
    -> FactId
    -> Decision.DecisionId
    -> Journal.EntryId
    -> Day
    -> Money
    -> DisposalAccounts
    -> Reason
    -> Bool
    -> AssetState
    -> Either [AssetError] [AssetEffect]
disposeAsset context i fact decision entry date proceeds accounts reason post state = do
    resource <- requireResource i state
    valuation <- requireActiveValuation i state
    _ <-
        toEither
            ( check (factKindMatches context fact [Fact.ResourceDisposal]) (InvalidDisposalFact fact)
                *> check (date >= acquiredOn (resourceInput resource)) (InvalidDisposalDate date)
                *> check (minor proceeds >= 0) NegativeProceeds
                *> validateOpen posting date
                *> validateDepreciationThrough
                    posting
                    (Decision.decisionPolicies (assetDecisionContext context))
                    ledger
                    resource
                    valuation
                    date
            )
    let
        (cost, accumulated) = assetBalances valuation ledger date
    lines' <- disposalLines i valuation.assetAccounts accounts (minor proceeds) cost accumulated
    let
        input =
            systemDecision
                (RefFact fact :| [RefResource i])
                Decision.Recognition
                Policy.Dispose
                (Decision.Postings lines' Nothing)
                (Just reason)
                date
    events <-
        assetDecide
            context
            state
            ( Decision.RecordDecision
                decision
                input
                (Just (Decision.JournalTarget entry Journal.ClosingAdjustment "固定資産の処分" post Nothing [] Nothing))
            )
    pure (events <> assetChanged (AssetDisposed i (Disposal date fact decision entry proceeds reason)))
    where
        posting = Decision.decisionPostingContext (assetDecisionContext context)
        ledger = Decision.decisionLedger (assetDecisionContext context)
