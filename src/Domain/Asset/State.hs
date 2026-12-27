{-# LANGUAGE OverloadedRecordDot #-}

-- | 資産の集約の状態・コマンド・イベント・失敗。
module Domain.Asset.State
    ( AssetContext (..)
    , AssetState (..)
    , emptyAssets
    , findResource
    , allResources
    , findValuation
    , assetValuations
    , AssetCommand (..)
    , AssetEvent (..)
    , AssetEffect (..)
    , AssetError (..)
    , applyEvent
    , requireResource
    , requireActiveValuation
    , factKindMatches
    , assetChanged
    )
where

import Data.Data (Data)
import Data.Map.Strict (Map)
import Data.Maybe (isJust)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map

import Domain.Asset.Resource
import Domain.Fact (FactId)
import Domain.Period.FiscalYear (PeriodId (..))
import Domain.Shared.Money
import Domain.Shared.Occasion (Occasion (..))
import Domain.Shared.Reason (Reason)

import Domain.Decision qualified as Decision
import Domain.Fact qualified as Fact
import Domain.Ledger.Journal qualified as Journal


data AssetContext = AssetContext {
    assetDecisionContext :: Decision.DecisionContext
    , assetDecisions :: Decision.DecisionState
    , assetOccasion :: Occasion
    }


data AssetState = AssetState !(Map ResourceId EconomicResource) !(Map ResourceId AssetValuation)
    deriving stock (Data, Eq, Generic, Show)


emptyAssets :: AssetState
emptyAssets = AssetState Map.empty Map.empty


findResource :: ResourceId -> AssetState -> Maybe EconomicResource
findResource i (AssetState resources _) = Map.lookup i resources


allResources :: AssetState -> [EconomicResource]
allResources (AssetState resources _) = Map.elems resources


findValuation :: ResourceId -> AssetState -> Maybe AssetValuation
findValuation i (AssetState _ valuations) = Map.lookup i valuations


assetValuations :: AssetState -> [AssetValuation]
assetValuations (AssetState _ valuations) = Map.elems valuations


data AssetCommand
    = RegisterResource ResourceId ResourceInput
    | MarkAvailable ResourceId Day Reason
    | EstablishValuation
        ResourceId
        Decision.DecisionId
        Decision.DecisionId
        AssetAccounts
        Money
        EstimateInput
        Reason
    | ReviseEstimate ResourceId Decision.DecisionId Day EstimateInput Reason
    | RunDepreciation PeriodId Day (Map ResourceId (Decision.DecisionId, Journal.EntryId)) Bool
    | DisposeAsset
        ResourceId
        FactId
        Decision.DecisionId
        Journal.EntryId
        Day
        Money
        DisposalAccounts
        Reason
        Bool
    deriving stock (Data, Eq, Generic, Show)


data AssetEvent
    = ResourceRegistered EconomicResource
    | ResourceMadeAvailable ResourceId Day Reason
    | AssetValuationEstablished AssetValuation
    | AssetEstimateRevised ResourceId EstimateVersion
    | AssetDisposed ResourceId Disposal
    deriving stock (Data, Eq, Generic, Show)


data AssetEffect = AssetChanged AssetEvent | AssetDecisionEffect Decision.DecisionEffect
    deriving stock (Data, Eq, Generic, Show)


data AssetError
    = InvalidUsefulLife
    | NegativeAssetBase
    | InvalidResidual
    | DuplicateResourceId ResourceId
    | ResourceNotFound ResourceId
    | MissingResourceName
    | AvailableBeforeAcquisition
    | AlreadyAvailable ResourceId
    | InvalidAcquisitionFact FactId
    | ValuationAlreadyExists ResourceId
    | ValuationNotFound ResourceId
    | InvalidRecognition Decision.DecisionId
    | RecognitionCostMismatch
    | InvalidAssetAccounts
    | AssetPeriodNotOpen Day
    | WrongDepreciationPeriod PeriodId Day
    | InvalidEstimateDate Day
    | MissingDepreciationIds ResourceId
    | AssetAlreadyDisposed ResourceId
    | InvalidDisposalFact FactId
    | InvalidDisposalDate Day
    | NegativeProceeds
    | DepreciationNotPosted ResourceId PeriodId
    | AssetDecisionError Decision.DecisionError
    | InvalidAssetJournalAmount
    | -- | 受け取った資産の記録と、一緒に記録した判断の内容が合わない
      AssetDecisionMismatch Decision.DecisionId
    deriving stock (Data, Eq, Generic, Show)


applyEvent :: AssetState -> AssetEvent -> AssetState
applyEvent (AssetState resources valuations) = \case
    ResourceRegistered resource -> AssetState (Map.insert (resourceId resource) resource resources) valuations
    ResourceMadeAvailable i date _ ->
        AssetState
            ( Map.adjust
                (\(EconomicResource key input) -> EconomicResource key (input {availableOn = Just date}))
                i
                resources
            )
            valuations
    AssetValuationEstablished valuation -> AssetState resources (Map.insert valuation.valuedResource valuation valuations)
    AssetEstimateRevised i version ->
        change i (\valuation -> valuation {estimates = version NE.<| valuation.estimates})
    AssetDisposed i result ->
        change i (\valuation -> valuation {disposal = Just result})
    where
        change i f = AssetState resources (Map.adjust f i valuations)


requireResource :: ResourceId -> AssetState -> Either [AssetError] EconomicResource
requireResource i = maybe (Left [ResourceNotFound i]) Right . findResource i


-- | 処分していない評価。
requireActiveValuation :: ResourceId -> AssetState -> Either [AssetError] AssetValuation
requireActiveValuation i state = case findValuation i state of
    Nothing -> Left [ValuationNotFound i]
    Just value
        | isJust (valuationDisposal value) -> Left [AssetAlreadyDisposed i]
        | otherwise -> Right value


-- | 確定した事実で、求める種類のもの。受け取るときは、並行した訂正・取消を断る理由にせず、いずれかの版の種類で確かめる。
factKindMatches :: AssetContext -> FactId -> [Fact.FactKind] -> Bool
factKindMatches context i kinds = case Fact.findFact i (Decision.decisionFacts (assetDecisionContext context)) of
    Just fact -> case assetOccasion context of
        Recording -> Fact.factStatus fact == Fact.Confirmed && isKindOf (Fact.currentRevision fact)
        Receiving -> Fact.factStatus fact /= Fact.Draft && any isKindOf (Fact.factRevisions fact)
    Nothing -> False
    where
        isKindOf revision = Fact.kind (Fact.revisionContent revision) `elem` kinds


assetChanged :: AssetEvent -> [AssetEffect]
assetChanged = (: []) . AssetChanged
