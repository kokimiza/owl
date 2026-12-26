{- | 復旧コードで鍵を戻した端末が、ほかの端末の署名公開鍵を正本から取り戻す（9.8.5）。

復旧パッケージにある公開鍵は、それを封じた端末のものだけなので、そのままではほかの端末が書いた記録を検証できない。
-}
module Infrastructure.Membership.Signers (restoreTrustedSigners) where

import Control.Monad.Except (ExceptT (..), runExceptT, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Either (partitionEithers)
import Data.Map.Strict (Map)
import Data.UUID.Types (UUID)

import Data.Map.Strict qualified as Map

import Domain.Book (BookId, bookMembership)
import Domain.Book.Transaction (TxHeader (..))
import Domain.Membership (findAllMembers)
import Domain.Shared.Id (Id (..), Kind (KTx))
import Infrastructure.Codec (TxBody (..))
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.Membership.Keys (writeTrustedPins)
import Infrastructure.Store.Layout
import Infrastructure.Store.Object (verifyObject)
import Infrastructure.Store.Pack (decodePack)
import Infrastructure.Store.Tx (StoredBook (..), StoredTx (..))
import Infrastructure.Store.Tx.Assemble (assemble, attestedTx)
import Infrastructure.Store.Tx.Observation (observe, observedObjects, observedPacks)


{- | 復旧コードから戻した公開鍵で検証できる記録から始め、その記録が登録した端末の公開鍵を加えて、検証できる記録が
増えなくなるまで繰り返す。

署名が合うだけの登録は使わない。親がそろった記録だけを、帳簿を開くときと同じ検証（書いた端末が、祖先の帳簿の上で構成員を
管理できたか）で組み立て、その構成員だけを加える。
-}
restoreTrustedSigners :: KeyStore -> BookId -> UUID -> FilePath -> IO (Either StoreError ())
restoreTrustedSigners keys book@(Id repository) peer root = guarded do
    observed <- observe root peer
    loose <- sequenceA [(named,) <$> readStrict file | (Just named, file) <- observedObjects observed]
    packed <- traverse (fmap decodePack . readStrict) (observedPacks observed)
    -- 壊れた Pack は、この後に帳簿を開くときに断る
    let
        (_, packs) = partitionEithers packed
    runExceptT (go 0 Map.empty (loose <> concat packs))
    where
        go known verified unread = do
            results <- liftIO (traverse attempt unread)
            let
                (stillUnread, txs) = partitionEithers results
                verified' = verified <> Map.fromList [(idOf tx, tx) | tx <- txs]
                connected = connectedTxs verified'
            if Map.size connected == known
                then pure ()
                else do
                    stored <- ExceptT (pure (assemble book connected Nothing Map.empty Nothing []))
                    withExceptT (StoreFailed . detailReason) . ExceptT $
                        writeTrustedPins keys repository peer (findAllMembers (bookMembership (storedState stored)))
                    go (Map.size connected) verified' stillUnread
        attempt object@(named, bytes) = do
            opened <- verifyObject keys peer book (Just named) bytes
            pure case opened of
                Right v | Right tx <- attestedTx book (Just named) v -> Right tx
                _ -> Left object
        idOf = txId . bodyHeader . stxBody


-- | 最初の記録から、親が欠けずにつながっているもの。
connectedTxs :: Map (Id 'KTx) StoredTx -> Map (Id 'KTx) StoredTx
connectedTxs = go Map.empty
    where
        go connected rest
            | Map.null ready = connected
            | otherwise = go (connected <> ready) waiting
            where
                (ready, waiting) = Map.partition (all (`Map.member` connected) . Map.keys . bodyParents . stxBody) rest
