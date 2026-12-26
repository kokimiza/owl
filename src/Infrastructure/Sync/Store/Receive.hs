-- | 受け取ったオブジェクトを隔離に置き、昇格を試みる。
module Infrastructure.Sync.Store.Receive
    ( receiveObject
    )
where

import Data.ByteString (ByteString)
import Data.Traversable (for)
import Data.UUID.Types (UUID)
import System.Directory (doesFileExist)

import Data.ByteString qualified as BS

import Domain.Shared.Id (Id (..))
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.IdGen (generateId)
import Infrastructure.Store.Identity (loadIdentity)
import Infrastructure.Store.Layout (StoreError (..), readStrict)
import Infrastructure.Store.Object
    ( maxObjectBytes
    , verifiedBodyBytes
    , verifiedKind
    , verifyObject
    )
import Infrastructure.Sync.Store.Inventory
import Infrastructure.Sync.Store.Promote
import Infrastructure.Sync.Store.Quarantine


{- | 受け取ったオブジェクトを Quarantine に置いて検証・昇格する。
既に正本・Quarantine にあるものは重複として捨てる（FR-SYN-006）。
-}
receiveObject
    :: KeyStore -> FilePath -> UUID -> UUID -> UUID -> ByteString -> IO (Either StoreError Promotion)
receiveObject keys root peer from objectId bytes
    | BS.length bytes > maxObjectBytes =
        pure (Right (Promotion 0 0 1))
    | otherwise = do
        known <- syncInventory root
        if objectId `elem` known
            then do
                existing <- existingBytes root objectId
                same <- maybe (pure False) (sameSigned objectId bytes) existing
                if same
                    then pure (Right (Promotion 0 0 0))
                    else do
                        Id evidenceId <- generateId
                        storeQuarantined root from evidenceId bytes (Just EquivocationReason)
                        pure (Right (Promotion 0 0 1))
            else do
                storeQuarantined root from objectId bytes Nothing
                promoteQuarantine keys root peer
    where
        -- 値を消した写し（9.15.3）は、バイト列が違っても署名した body が同じ。重複として捨てる
        sameSigned objectId' new old
            | new == old = pure True
            | otherwise =
                loadIdentity root >>= \case
                    Right (Just book) -> do
                        opened <- for [new, old] (verifyObject keys peer book (Just objectId'))
                        pure case opened of
                            [Right a, Right b] ->
                                (verifiedKind a, verifiedBodyBytes a) == (verifiedKind b, verifiedBodyBytes b)
                            _ -> False
                    _ -> pure False
        existingBytes r oid = do
            promoted <- syncObjectBytes r oid
            case promoted of
                Just b -> pure (Just b)
                Nothing -> do
                    let
                        file = quarantinePath r oid
                    exists <- doesFileExist file
                    if exists then Just <$> readStrict file else pure Nothing
