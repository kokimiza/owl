{- | 同期の受け渡しの実装（設計書 9.11）。

hushway が運ぶ暗号化オブジェクト・Manifest・原本の区切りを、帳簿の正本とつなぐ。
受信オブジェクトは Quarantine で検証してから昇格し、原本は権限を確かめてから
転送鍵（EEK で包装）で暗号化した区切りで渡す。
-}
module Infrastructure.Sync.Handler
    ( bookSyncHandler
    , claimLease
    , discoveryValue
    , sealEvidencePiece
    , openEvidencePiece
    , evidenceChunkSize
    )
where

import Control.Monad (void, when)
import Data.ByteString (ByteString)

import Crypto.Hash qualified as Hash
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID

import Domain.Book (TxHeader (..), bookMembership)
import Domain.Event (DomainEvent (..))
import Domain.Membership (membershipOrganization)
import Domain.Shared.Actor (Actor)
import Domain.Shared.Id (Id (..))
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.Engine (SyncHandler (..))
import Infrastructure.Membership (isCurrentPeer)
import Infrastructure.OpenBook.Session (OpenBook (..), openBook)
import Infrastructure.Sync.Handler.Evidence
import Infrastructure.Sync.Handler.Lease
import Infrastructure.Sync.Handler.Piece
import Infrastructure.Sync.Store
    ( manifestReply
    , mergeInTurn
    , receiveManifestReply
    , receiveObject
    , syncObjectBytes
    )

import Infrastructure.Sync.Store qualified as SyncStore


-- | mDNS に載せる不透明な組織の値。組織 ID そのものは載せない（9.10.1）。
discoveryValue :: KeyStore -> FilePath -> UUID.UUID -> Actor -> IO ByteString
discoveryValue keys root peer actor = do
    opened <- openBook keys peer actor root
    pure case opened of
        Right b
            | Just (Id org) <- membershipOrganization (bookMembership (openedState b)) ->
                BA.convert (Hash.hashWith Hash.SHA256 (TE.encodeUtf8 ("owl/discovery/1" <> UUID.toText org)))
        _ -> BS.empty


bookSyncHandler :: KeyStore -> FilePath -> UUID.UUID -> Actor -> SyncHandler
bookSyncHandler keys root peer actor =
    SyncHandler {
        syncInventory = SyncStore.syncInventory root
        , syncObject = syncObjectWithPriority keys root peer actor
        , syncManifest = manifestReply keys root peer
        , -- 失効した端末からは受け取らない（失効を知らずに古い Epoch で作った記録を Epoch では見分けられない。6.22.2）
          syncReceived = \from objectId body ->
            fromMember from (receiveObject keys root peer from objectId body)
        , syncReceivedManifest = \from body ->
            fromMember from (receiveManifestReply keys root peer from body)
        , syncEvidence = serveEvidence keys root peer actor
        , syncEvidenceChunk = const (pure ())
        , syncEvidenceFailed = \_ _ _ -> pure ()
        , syncAuthenticated = const (pure ())
        , syncLeaseAnnounced = receiveLease keys root peer actor
        , syncSettled = mergeInTurn keys root peer
        }
    where
        fromMember :: UUID.UUID -> IO a -> IO ()
        fromMember from receive = do
            member <- isCurrentPeer keys root peer from
            when member (void receive)


{- | 転送するオブジェクトと、その優先クラス（9.11.5）。
構成員の変更・利用者の構成の変更を含む Tx は優先する。鍵の更新は
Envelope の鍵の版で表れ Tx には現れないため、ここでは構成員の変更だけを見る。
-}
syncObjectWithPriority
    :: KeyStore -> FilePath -> UUID.UUID -> Actor -> UUID.UUID -> IO (Maybe (Bool, ByteString))
syncObjectWithPriority keys root peer actor objectId = do
    bytes <- syncObjectBytes root objectId
    case bytes of
        Nothing -> pure Nothing
        Just body -> do
            opened <- openBook keys peer actor root
            let
                priority = case opened of
                    Right b ->
                        any
                            ( \(header, events) ->
                                txId header == Id objectId
                                    && any isPriorityEvent events
                            )
                            (openedTxHistory b)
                    Left _ -> False
            pure (Just (priority, body))
    where
        isPriorityEvent = \case
            MembershipEvent _ -> True
            ActorEvent _ -> True
            _ -> False
