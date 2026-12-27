{-# LANGUAGE OverloadedRecordDot #-}

-- | 経済的資源と、資産の評価の値オブジェクト・見積りの版（設計書 6.15）。
module Domain.Asset.Resource
    ( ResourceId
    , ResourceInput (..)
    , EconomicResource (..)
    , resourceId
    , resourceInput
    , AssetAccounts (..)
    , DisposalAccounts (..)
    , EstimateInput (..)
    , EstimateVersion (..)
    , estimateBase
    , estimateInput
    , estimateDecision
    , estimateEffectiveFrom
    , Disposal (..)
    , disposalEntry
    , AssetValuation (..)
    , valuationEstimates
    , valuationCost
    , valuationDisposal
    )
where

import Data.Data (Data)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.List.NonEmpty qualified as NE

import Domain.Book.Account (AccountId)
import Domain.Fact (FactId)
import Domain.Shared.Id
import Domain.Shared.Money
import Domain.Shared.Reason (Reason)

import Domain.Decision qualified as Decision
import Domain.Ledger.Journal qualified as Journal


type ResourceId = Id 'KResource


data ResourceInput = ResourceInput {
    resourceName :: Text
    , acquiredOn :: Day
    , availableOn :: Maybe Day
    , serialNumber :: Maybe Text
    , acquisitionFacts :: [FactId]
    }
    deriving stock (Data, Eq, Generic, Show)


data EconomicResource = EconomicResource ResourceId ResourceInput
    deriving stock (Data, Eq, Generic, Show)


resourceId :: EconomicResource -> ResourceId
resourceId (EconomicResource i _) = i


resourceInput :: EconomicResource -> ResourceInput
resourceInput (EconomicResource _ input) = input


data AssetAccounts = AssetAccounts AccountId AccountId AccountId
    deriving stock (Data, Eq, Generic, Show)


data DisposalAccounts = DisposalAccounts AccountId AccountId AccountId
    deriving stock (Data, Eq, Generic, Show)


data EstimateInput = EstimateInput Int Money deriving stock (Data, Eq, Generic, Show)


-- | 見積りの版。決めるのは耐用年数と残存価額だけで、端数処理は償却する日の方針に従う（設計書 6.15.2）。
data EstimateVersion = EstimateVersion {
    carryingBase :: Money
    , estimateKey :: Decision.DecisionId
    , effectiveFrom :: Day
    , estimateTerms :: EstimateInput
    }
    deriving stock (Data, Eq, Generic, Show)


estimateBase :: EstimateVersion -> Money
estimateBase = (.carryingBase)


estimateInput :: EstimateVersion -> EstimateInput
estimateInput = (.estimateTerms)


estimateDecision :: EstimateVersion -> Decision.DecisionId
estimateDecision = (.estimateKey)


estimateEffectiveFrom :: EstimateVersion -> Day
estimateEffectiveFrom = (.effectiveFrom)


data Disposal = Disposal Day FactId Decision.DecisionId Journal.EntryId Money Reason
    deriving stock (Data, Eq, Generic, Show)


-- | 処分の仕訳。
disposalEntry :: Disposal -> Journal.EntryId
disposalEntry (Disposal _ _ _ entry _ _) = entry


data AssetValuation = AssetValuation {
    valuedResource :: ResourceId
    , capitalization :: Decision.DecisionId
    , assetAccounts :: AssetAccounts
    , acquisitionCost :: Money
    , estimates :: NonEmpty EstimateVersion
    , disposal :: Maybe Disposal
    }
    deriving stock (Data, Eq, Generic, Show)


valuationEstimates :: AssetValuation -> [EstimateVersion]
valuationEstimates = NE.toList . (.estimates)


valuationCost :: AssetValuation -> Money
valuationCost = (.acquisitionCost)


valuationDisposal :: AssetValuation -> Maybe Disposal
valuationDisposal = (.disposal)
