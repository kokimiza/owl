-- | 同期の受け渡し（設計書 6.21.5・9.11、eyrie 設計書 11.5・11.10）。
module Infrastructure.Sync.HandlerSpec (spec) where

import Data.Foldable (traverse_)
import Data.List (sort)
import Data.Time.Clock (addUTCTime, getCurrentTime)
import Eyrie (limitBytes)
import Test.Hspec

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS

import Domain.Book (bookMembership)
import Domain.Book.Merge (mergeWaitMicrosFor)
import Domain.Membership
    ( currentMember
    , findAllMembers
    , memberPeer
    , membershipOrganization
    )
import Domain.Shared.Id (Id (..))
import Domain.Storage.Discovery (LeaseScope (..), mkDiscoveryLease)
import Infrastructure.Crypto.KeyStore (KeySlot (SigningKey), readKey)
import Infrastructure.Engine (SyncHandler (..))
import Infrastructure.Ipc.Message (ToEngine (..), encodeToEngine, maxMessage)
import Infrastructure.Lineage.Exchange (parcelLimit)
import Infrastructure.OpenBook (OpenBook (..), revokeWithRotation)
import Infrastructure.Storage.Discovery (loadLeaseAnnouncements, signLeaseAnnouncement)
import Infrastructure.Sync.Handler (bookSyncHandler)
import Support.ApprovalBook (accepted, approvalBook, approvalKeys, approvalRoot, withApprovalBook)
import Support.Devices (Device (..), deliver, hasEverythingOf, lost, open, record, withThree)
import Support.Fixtures (expectJust, expectRight, mkId)
import Support.Store (testPeer)


handlerOf :: Device -> IO SyncHandler
handlerOf d = bookSyncHandler (deviceKeys d) (deviceRoot d) (devicePeer d) (deviceActor d)


spec :: Spec
spec = do
    describe "記録の挨拶と伝文の受け渡し" do
        it "FR-SYN-005 挨拶に答えた伝文を受け取ると、相手の記録に追いつく" $
            withThree \_ owner second _ -> do
                record owner
                ownerHandler <- handlerOf owner
                secondHandler <- handlerOf second
                hello <-
                    syncAuthenticated secondHandler (devicePeer owner)
                        >>= expectJust "a greeting"
                (parcels, cut) <- syncGreeting ownerHandler (devicePeer second) hello
                cut `shouldBe` False
                parcels `shouldSatisfy` (not . null)
                traverse_ (\parcel -> BS.length parcel `shouldSatisfy` (<= limitBytes parcelLimit)) parcels
                traverse_
                    (\parcel -> syncParcel secondHandler (devicePeer owner) parcel `shouldReturn` False)
                    parcels
                second `hasEverythingOf` owner
        it "FR-MEM-003 失効した相手には、一覧・告知・原本・伝文を渡さず、接続を切る" $
            withThree \code owner second third -> do
                deliver id owner second
                deliver id owner third
                session <- open owner
                _ <- revokeWithRotation session (Id (devicePeer third)) lost code >>= accepted
                handler <- handlerOf owner
                thirdHandler <- handlerOf third
                hello <-
                    syncAuthenticated thirdHandler (devicePeer owner)
                        >>= expectJust "a greeting"
                syncGreeting handler (devicePeer third) hello `shouldReturn` ([], True)
                syncAuthenticated handler (devicePeer third) `shouldReturn` Nothing
                syncInventory handler (Just (devicePeer third)) `shouldReturn` ([], True)
                syncObject handler (devicePeer third) testPeer `shouldReturn` (Nothing, True)
                syncManifest handler (devicePeer third) `shouldReturn` (Nothing, True)
                syncParcel handler (devicePeer third) "junk" `shouldReturn` True
                evidence <- syncEvidence handler (devicePeer third) testPeer 0
                evidence `shouldSatisfy` either (const True) (const False)
                revoked <- syncRevoked handler
                revoked `shouldContain` [devicePeer third]
        it "11.10 伝文の上限は、包む分を入れても 16MiB に収まる" do
            limitBytes parcelLimit + 1 `shouldSatisfy` (<= 16 * 1024 * 1024)
            BS.length (encodeToEngine (SendParcel 1 (BS.replicate (limitBytes parcelLimit) 0)))
                `shouldSatisfy` (<= maxMessage)
        it "11.10 統合の待ちは 2 秒と、順番ごとに 0.5 秒" $
            withThree \_ owner second third -> do
                session <- open owner
                let
                    membership = bookMembership (openedState session)
                    peers =
                        sort
                            [ memberPeer member
                            | member <- findAllMembers membership
                            , currentMember (memberPeer member) membership /= Nothing
                            ]
                    devices = [owner, second, third]
                length peers `shouldBe` 3
                map (\peer -> mergeWaitMicrosFor peer membership) peers
                    `shouldBe` [2000000, 2500000, 3000000]
                length devices `shouldBe` 3
    describe "6.21.5 届いた Discovery Lease の告知" do
        it "保存先の登録より先に届いても、構成員の署名があれば捨てずに保存し、署名の合わないものは保存しない" $
            withApprovalBook \book -> do
                now <- getCurrentTime
                handler <-
                    bookSyncHandler (approvalKeys book) (approvalRoot book) testPeer (openedActor (approvalBook book))
                let
                    opened = approvalBook book
                    receive = syncLeaseAnnounced handler testPeer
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
