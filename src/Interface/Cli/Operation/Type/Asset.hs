-- | 固定資産の操作（設計書 11.2）。識別子はまだ解決していない文字列。
module Interface.Cli.Operation.Type.Asset (AssetOperation (..)) where

import Application.Port.Asset.DisposeAsset (DisposeAssetRequest (..))
import Application.Port.Asset.EstablishValuation (EstablishValuationRequest (..))
import Application.Port.Asset.MarkAvailable (MarkAvailableRequest (..))
import Application.Port.Asset.RegisterResource (RegisterResourceRequest (..))
import Application.Port.Asset.ReviseEstimate (ReviseEstimateRequest (..))
import Application.Port.Asset.RunDepreciation (RunDepreciationRequest (..))


data AssetOperation
    = RegisterResourceOp RegisterResourceRequest
    | MarkAvailableOp MarkAvailableRequest
    | EstablishValuationOp EstablishValuationRequest
    | ReviseEstimateOp ReviseEstimateRequest
    | RunDepreciationOp RunDepreciationRequest
    | DisposeAssetOp DisposeAssetRequest
    deriving stock (Eq, Show)
