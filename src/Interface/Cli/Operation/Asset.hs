-- | 固定資産の構文。
module Interface.Cli.Operation.Asset
    ( assetOperation
    )
where

import Data.Text qualified as T

import Application.Port.Asset.DisposeAsset (DisposeAssetRequest (..))
import Application.Port.Asset.EstablishValuation (EstablishValuationRequest (..))
import Application.Port.Asset.MarkAvailable (MarkAvailableRequest (..))
import Application.Port.Asset.RegisterResource (RegisterResourceRequest (..))
import Application.Port.Asset.ReviseEstimate (ReviseEstimateRequest (..))
import Application.Port.Asset.RunDepreciation (RunDepreciationRequest (..))
import Application.Port.Resolve.Input (EstimateRequest (..))
import Interface.Cli.Args
import Interface.Cli.Operation.Type


-- | @owl asset register|available|establish|revise|depreciate|dispose@（FR-AST-*）
assetOperation :: [String] -> Maybe (FilePath, Operation)
assetOperation args = do
    (book, a) <-
        parsed
            ["--draft"]
            ["--fact"]
            [ "--acquired"
            , "--available"
            , "--serial"
            , "--date"
            , "--reason"
            , "--recognition"
            , "--asset-account"
            , "--accumulated-account"
            , "--expense-account"
            , "--cost"
            , "--life-months"
            , "--residual"
            , "--from"
            , "--fact"
            , "--proceeds"
            , "--cash-account"
            , "--gain-account"
            , "--loss-account"
            ]
            args
    let
        estimate = EstimateRequest <$> number "--life-months" a <*> number "--residual" a
        post = not (flag "--draft" a)
    fmap (book,) $ case positional a of
        ["register", name] ->
            OnAsset . RegisterResourceOp
                <$> ( RegisterResourceRequest (T.pack name)
                        <$> day "--acquired" a
                        <*> optionalDay "--available" a
                        <*> pure (text "--serial" a)
                        <*> pure (many "--fact" a)
                    )
        ["available", resource] ->
            OnAsset . MarkAvailableOp
                <$> (MarkAvailableRequest (T.pack resource) <$> day "--date" a <*> required "--reason" a)
        ["establish", resource] ->
            OnAsset . EstablishValuationOp
                <$> ( EstablishValuationRequest (T.pack resource)
                        <$> required "--recognition" a
                        <*> required "--asset-account" a
                        <*> required "--accumulated-account" a
                        <*> required "--expense-account" a
                        <*> number "--cost" a
                        <*> estimate
                        <*> required "--reason" a
                    )
        ["revise", resource] ->
            OnAsset . ReviseEstimateOp
                <$> (ReviseEstimateRequest (T.pack resource) <$> day "--from" a <*> estimate <*> required "--reason" a)
        ["depreciate", period] ->
            OnAsset . RunDepreciationOp . (\on -> RunDepreciationRequest (T.pack period) on post)
                <$> day "--date" a
        ["dispose", resource] -> do
            fact <- case many "--fact" a of
                [f] -> Just f
                _ -> Nothing
            OnAsset . DisposeAssetOp
                <$> ( DisposeAssetRequest (T.pack resource) fact
                        <$> day "--date" a
                        <*> number "--proceeds" a
                        <*> required "--cash-account" a
                        <*> required "--gain-account" a
                        <*> required "--loss-account" a
                        <*> required "--reason" a
                        <*> pure post
                    )
        _ -> Nothing
