-- | 分岐が残っている間の記録（設計書 9.5.2、FR-DST-009）。
module Domain.Book.Branch
    ( ownBranchTip
    , isRecordableWhileDiverged
    )
where

import Data.List.NonEmpty (NonEmpty)
import Data.Ord (Down (..), comparing)
import Data.Set (Set)

import Data.List.NonEmpty qualified as NE
import Data.Set qualified as Set

import Domain.Book.TxHistory (TxHistory, ancestorsOf)
import Domain.Event (DomainEvent (..), isBookWide)
import Domain.Shared.Id (Id, Kind (KTx))


{- | 自端末の系列の末端：自端末の書いた Tx（@own@）を最も多く含む系列のもの。同じなら Tx ID の小さい方
（まだ何も書いていない端末でも、どちらかに決まる）。新しい Tx の親にする。
-}
ownBranchTip :: TxHistory -> Set (Id 'KTx) -> NonEmpty (Id 'KTx) -> Id 'KTx
ownBranchTip txs own = NE.head . NE.sortBy (comparing \tip -> (Down (ownRecords tip), tip))
    where
        ownRecords = Set.size . Set.intersection own . ancestorsOf txs


{- | 分岐が残っていても記録できるか。締め・再開・方針・利用者・端末・鍵など、帳簿全体に効く記録は、末端が一つになるまで
待つ。勘定科目の追加は、記帳に要ることがあるので待たない。
-}
isRecordableWhileDiverged :: Foldable f => f DomainEvent -> Bool
isRecordableWhileDiverged = all \case
    AccountEvent _ -> True
    event -> not (isBookWide event)
