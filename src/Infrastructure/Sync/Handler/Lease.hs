-- | 仕事の譲り受け（設計書 9.11.5）。
module Infrastructure.Sync.Handler.Lease
    ( receiveLease
    , claimLease
    )
where

import Data.ByteString (ByteString)
import Data.Maybe (mapMaybe)
import Data.Time.Clock (NominalDiffTime, getCurrentTime)

import Data.ByteArray qualified as BA
import Data.UUID.Types qualified as UUID

import Domain.Book (bookMembership, bookStorage)
import Domain.Membership (membershipOrganization)
import Domain.Shared.Actor (Actor)
import Domain.Shared.Id (Id (..))
import Domain.Storage (findStorage)
import Domain.Storage.Discovery
    ( DiscoveryDecision (..)
    , LeaseScope (..)
    , RescanReason
    , decideDiscovery
    )
import Domain.Storage.Provider (StorageId)
import Infrastructure.Crypto.KeyStore (KeySlot (..), KeyStore, readKey)
import Infrastructure.OpenBook.Session (OpenBook (..), openBook)
import Infrastructure.Storage.Discovery
    ( loadLeaseAnnouncements
    , recordLeaseAnnouncement
    , signLeaseAnnouncement
    , verifyLeaseAnnouncement
    )


{- | Discovery Lease の告知を受け取る（6.21.5）。

署名・Membership・組織と帳簿の範囲を検証できた告知だけをローカルに保存する。検証できない告知は黙って捨てる（担当の判定に使わない）。
-}
receiveLease
    :: KeyStore -> FilePath -> UUID.UUID -> Actor -> UUID.UUID -> ByteString -> IO ()
receiveLease keys root peer actor _from announcement = do
    opened <- openBook keys peer actor root
    case opened of
        Right b
            | Just org <- membershipOrganization (bookMembership (openedState b))
            , Just book <- openedRepository b
            , Just _lease <-
                verifyLeaseAnnouncement
                    (bookMembership (openedState b))
                    org
                    book
                    -- 保存先の登録より告知が先に届くことがある。hushway は同じ告知を二度渡さないので捨てずに保存し、
                    -- 保存先があるかは担当を決めるとき（'claimLease'）に確かめる
                    (const True)
                    announcement -> do
                now <- getCurrentTime
                _ <- recordLeaseAnnouncement root now announcement
                pure ()
        _ -> pure ()


{- | 保存先の探索担当を決める（6.21.5）。

保存済みの検証済み告知から判定し、自端末が担当になるときは Lease に署名して
保存し、告知のバイト列を返す（認証済みの端末へは同期のプロセスの
'Infrastructure.Engine.watchBook' が送る）。他端末が担当の間は理由があるときだけ走査してよい。
組織・保存先が無い、署名鍵が読めないときは 'Nothing'（担当にならない）。
-}
claimLease
    :: KeyStore
    -> FilePath
    -> UUID.UUID
    -> Actor
    -> StorageId
    -> NominalDiffTime
    -> Maybe RescanReason
    -> IO (Maybe (DiscoveryDecision, Maybe ByteString))
claimLease keys root peer actor storage duration reason = do
    opened <- openBook keys peer actor root
    case opened of
        Right b
            | Just org <- membershipOrganization (bookMembership (openedState b))
            , Just book@(Id repository) <- openedRepository b
            , Just _provider <- findStorage storage (bookStorage (openedState b)) -> do
                stored <- loadLeaseAnnouncements root
                let
                    known =
                        mapMaybe
                            ( verifyLeaseAnnouncement
                                (bookMembership (openedState b))
                                org
                                book
                                (\candidate -> maybe False (const True) (findStorage candidate (bookStorage (openedState b))))
                            )
                            stored
                now <- getCurrentTime
                case decideDiscovery now duration reason (Id peer) (LeaseScope org book storage) known of
                    Left _ -> pure Nothing
                    Right decision@(ScanUnderLease lease) -> do
                        seed <- readKey keys repository peer SigningKey
                        case seed of
                            Right (Just secret)
                                | Just announcement <-
                                    signLeaseAnnouncement (BA.convert secret) lease -> do
                                    _ <- recordLeaseAnnouncement root now announcement
                                    pure (Just (decision, Just announcement))
                            _ -> pure Nothing
                    Right decision -> pure (Just (decision, Nothing))
        _ -> pure Nothing
