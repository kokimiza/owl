-- | 同期で受け取ったものの扱い（設計書 6.21.5）。
module Infrastructure.Sync.HandlerSpec (spec) where

import Data.Time.Clock (addUTCTime, getCurrentTime)
import Test.Hspec

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS

import Domain.Book (bookMembership)
import Domain.Membership (membershipOrganization)
import Domain.Shared.Id (Id (..))
import Domain.Storage.Discovery (LeaseScope (..), mkDiscoveryLease)
import Infrastructure.Crypto.KeyStore (KeySlot (SigningKey), readKey)
import Infrastructure.Engine (SyncHandler (..))
import Infrastructure.OpenBook (OpenBook (..))
import Infrastructure.Storage.Discovery (loadLeaseAnnouncements, signLeaseAnnouncement)
import Infrastructure.Sync.Handler (bookSyncHandler)
import Support.ApprovalBook
import Support.Fixtures (expectJust, expectRight, mkId)
import Support.Store (testPeer)


spec :: Spec
spec = describe "6.21.5 届いた Discovery Lease の告知" $
    it "保存先の登録より先に届いても、構成員の署名があれば捨てずに保存し、署名の合わないものは保存しない" $
        withApprovalBook \book -> do
            now <- getCurrentTime
            let
                opened = approvalBook book
                receive =
                    syncLeaseAnnounced
                        (bookSyncHandler (approvalKeys book) (approvalRoot book) testPeer (openedActor opened))
                        testPeer
            organization <-
                expectJust "an organization" (membershipOrganization (bookMembership (openedState opened)))
            repository@(Id uuid) <- expectJust "a book" (openedRepository opened)
            seed <-
                readKey (approvalKeys book) uuid testPeer SigningKey
                    >>= expectRight "the key store"
                    >>= expectJust "a signing key"
            lease <-
                expectJust "a lease" $
                    mkDiscoveryLease
                        (LeaseScope organization repository (mkId 900))
                        (Id testPeer)
                        1
                        now
                        (addUTCTime 3600 now)
            genuine <- expectJust "an announcement" (signLeaseAnnouncement (BA.convert seed) lease)
            forged <- expectJust "an announcement" (signLeaseAnnouncement (BS.replicate 32 9) lease)
            receive forged
            loadLeaseAnnouncements (approvalRoot book) `shouldReturn` []
            receive genuine
            loadLeaseAnnouncements (approvalRoot book) `shouldReturn` [genuine]
