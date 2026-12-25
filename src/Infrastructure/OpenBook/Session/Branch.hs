-- | 分岐が残っている間の記録（設計書 9.5.2、FR-DST-009）。
module Infrastructure.OpenBook.Session.Branch
    ( onOwnBranch
    , refuseBookWide
    )
where

import Control.Monad (unless)
import Data.Bifunctor (first)

import Data.Map.Strict qualified as Map

import Application.Command.Env (Committed (..))
import Domain.Book (Lineage (..))
import Domain.Book.Branch (isRecordableWhileDiverged, ownBranchTip)
import Domain.Book.TxHistory (replayUpTo)
import Infrastructure.OpenBook.Session.State
import Infrastructure.Store.Tx (StoredBook (..), unreadableHistory)


{- | 判断に使う帳簿。分岐していれば、自端末の系列だけを再生した状態と、その末端にする
（相手の系列にだけある記録を前提にした Tx を作らないため）。保存のときの末端の照合には、元の帳簿を使う。
-}
onOwnBranch :: OpenBook -> Either Failure OpenBook
onOwnBranch session = case storedLineage (openedStored session) of
    Just lineage | openedDiverged session -> do
        let
            history = openedTxHistory session
            own = Map.keysSet (Map.filter (== openedPeer session) (openedAuthors session))
            tip = ownBranchTip history own (lineageTips lineage)
        state <- first (NotSaved . unreadableHistory) (replayUpTo history tip)
        Right session {openedState = state, openedTips = [tip]}
    _ -> Right session


-- | 分岐が残っている間は、帳簿全体に効く記録を確定しない（E-STO-004）。
refuseBookWide :: OpenBook -> Committed r -> Either Failure ()
refuseBookWide session committed =
    unless
        (not (openedDiverged session) || isRecordableWhileDiverged (committedEvents committed))
        (Left Diverged)
