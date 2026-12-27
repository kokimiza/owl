{-# LANGUAGE OverloadedRecordDot #-}

-- | 固定資産の取得、見積り、定額法による償却と処分（設計書 6.15）。
module Domain.Asset
    ( ResourceId
    , ResourceInput (..)
    , EconomicResource
    , resourceId
    , resourceInput
    , AssetAccounts (..)
    , DisposalAccounts (..)
    , EstimateInput (..)
    , EstimateVersion
    , estimateBase
    , estimateInput
    , estimateDecision
    , estimateEffectiveFrom
    , AssetValuation
    , Disposal
    , disposalEntry
    , valuationEstimates
    , valuationCost
    , hasPostedDepreciation
    , valuationDisposal
    , ScheduledCharge (..)
    , calculateStraightLine
    , schedule
    , AssetContext (..)
    , receive
    , receiveDepreciation
    , isDepreciationKey
    , AssetState
    , emptyAssets
    , findResource
    , allResources
    , findValuation
    , assetValuations
    , depreciationKey
    , carryingAmount
    , missingDepreciation
    , AssetCommand (..)
    , AssetEvent (..)
    , AssetEffect (..)
    , AssetError (..)
    , decide
    , applyEvent
    )
where

import Domain.Asset.Carrying
import Domain.Asset.Depreciation
import Domain.Asset.DepreciationService
import Domain.Asset.DisposalService
import Domain.Asset.Receipt
import Domain.Asset.Registration
import Domain.Asset.Resource
import Domain.Asset.State
import Domain.Asset.ValuationService


decide :: AssetContext -> AssetCommand -> AssetState -> Either [AssetError] [AssetEffect]
decide context command = case command of
    RegisterResource i input -> registerResource context i input
    MarkAvailable i date reason -> makeAvailable i date reason
    EstablishValuation i recognition estimate accounts cost assumptions reason ->
        establishValuation context i recognition estimate accounts cost assumptions reason
    ReviseEstimate i estimate date assumptions reason -> reviseEstimate context i estimate date assumptions reason
    RunDepreciation period date ids post -> \state -> runDepreciation context state period date ids post
    DisposeAsset i fact decision entry date proceeds accounts reason post ->
        disposeAsset context i fact decision entry date proceeds accounts reason post
