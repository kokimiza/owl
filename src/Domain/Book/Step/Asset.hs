-- | 届いた固定資産の記録の、やり直し（eyrie の設計書 8.4「固定資産の見積りの変更・処分と償却」）。
module Domain.Book.Step.Asset
    ( redecideAsset
    , redecideDepreciation
    )
where

import Control.Monad (unless)
import Data.Bifunctor (bimap, first)

import Domain.Asset
    ( AssetEffect (..)
    , AssetError (AssetDecisionMismatch)
    , AssetEvent (..)
    )
import Domain.Book (BookCommand (..), BookError (..), decideReceived)
import Domain.Book.Context
import Domain.Book.State
import Domain.Book.Step.Cell
import Domain.Event

import Domain.Asset qualified as Asset
import Domain.Decision qualified as Decision
import Domain.Ledger.Journal qualified as Journal


-- | @wroteInSame@ は、その範囲を同じ記録の中で書いたか。評価・見積り・処分は、判断の確定と一つの記録で行う。
redecideAsset :: (Cell -> Bool) -> AssetEvent -> BookState -> Either [BookError] [DomainEvent]
redecideAsset wroteInSame event = case event of
    ResourceRegistered resource ->
        decideReceived
            (WriteAsset (Asset.RegisterResource (Asset.resourceId resource) (Asset.resourceInput resource)))
    ResourceMadeAvailable i date reason -> decideReceived (WriteAsset (Asset.MarkAvailable i date reason))
    _ -> \state ->
        bimap
            (map BookAssetError)
            (\effects -> [AssetEvent changed | AssetChanged changed <- effects])
            ( Asset.receive
                (assetContext Journal.Receiving state)
                (wroteInSame . DecisionCell)
                event
                (bookAssets state)
            )


-- | 償却の判断の確定。金額と計算の過程、資産と期間の転記キーを確かめてから、仕訳まで含めてやり直す。
redecideDepreciation
    :: Decision.DecisionId -> Decision.JournalTarget -> BookState -> Either [BookError] [DomainEvent]
redecideDepreciation i target state = do
    decision <- maybe mismatch Right (Decision.findDecision i (bookDecisions state))
    (resource, period) <-
        first
            (map BookAssetError)
            (Asset.receiveDepreciation (assetContext Journal.Receiving state) decision (bookAssets state))
    unless
        ( Decision.targetPostingKey target == Just (Asset.depreciationKey resource period)
            && Decision.targetKind target == Journal.ClosingAdjustment
        )
        mismatch
    decideReceived (WriteDecision (Decision.ConfirmDecision i (Just target))) state
    where
        mismatch :: Either [BookError] a
        mismatch = Left [BookAssetError (AssetDecisionMismatch i)]
