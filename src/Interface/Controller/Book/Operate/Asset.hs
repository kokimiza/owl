-- | 固定資産の操作と、実行するユースケース・応答から示す識別子（設計書 11.2）。
module Interface.Controller.Book.Operate.Asset (assetWrite) where

import Application.Command.Asset.DisposeAsset (disposeAsset)
import Application.Command.Asset.EstablishValuation (establishValuation)
import Application.Command.Asset.MarkAvailable (markAvailable)
import Application.Command.Asset.RegisterResource (registerResource)
import Application.Command.Asset.ReviseEstimate (reviseEstimate)
import Application.Command.Asset.RunDepreciation (runDepreciation)
import Application.Port.Asset.DisposeAsset (DisposeAssetResponse (..))
import Application.Port.Asset.EstablishValuation (EstablishValuationResponse (..))
import Application.Port.Asset.MarkAvailable (MarkAvailableResponse (..))
import Application.Port.Asset.RegisterResource (RegisterResourceResponse (..))
import Application.Port.Asset.ReviseEstimate (ReviseEstimateResponse (..))
import Application.Port.Asset.RunDepreciation (DepreciationEntry (..), RunDepreciationResponse (..))
import Interface.Catalog.Cli.Operation (Done (..))
import Interface.Cli.Operation.Type.Asset
import Interface.Controller.Book.Operate.Write


assetWrite :: AssetOperation -> Write
assetWrite = \case
    RegisterResourceOp r -> Write (with registerResource r) ResourceRegistered (pure . responseResource) none
    MarkAvailableOp r -> Write (with markAvailable r) Available (pure . responseAvailableResource) none
    EstablishValuationOp r ->
        Write
            (with establishValuation r)
            Valued
            (\x -> [responseValuedResource x, responseEstimateDecision x])
            none
    ReviseEstimateOp r ->
        Write
            (with reviseEstimate r)
            Revised
            (\x -> [responseRevisedResource x, responseRevisionDecision x])
            none
    RunDepreciationOp r ->
        Write
            (with runDepreciation r)
            Depreciated
            (concatMap (\d -> [depreciatedResource d, depreciationEntry d]) . responseDepreciations)
            none
    DisposeAssetOp r ->
        Write
            (with disposeAsset r)
            Disposed
            (\x -> [responseDisposedResource x, responseDisposalDecision x, responseDisposalEntry x])
            none
