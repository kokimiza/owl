-- | 同期の受け渡し（設計書 6.21.5・9.11、eyrie 設計書 11.5・11.10）。
module Infrastructure.Sync.HandlerSpec (spec) where

import Data.Foldable (traverse_)
import Data.List (sort)
import Data.List.NonEmpty (toList)
import Data.Time.Clock (addUTCTime, getCurrentTime)
import Eyrie (limitBytes)
import Test.Hspec

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.Set qualified as Set

import Application.Command.Actor.Manage (registerActor)
import Application.Command.Chart.AddSubaccount (addSubaccount)
import Application.Port.Chart.AddSubaccount (AddSubaccountRequest (..))
import Domain.Book (bookMembership)
import Domain.Book.Merge (ConflictReport (..), mergeWaitMicrosFor)
import Domain.Membership
    ( MemberRole (Owner)
    , currentMember
    , findAllMembers
    , memberPeer
    , membershipOrganization
    )
import Domain.Shared.Actor (claimedActor)
import Domain.Shared.Id (Id (..), displayId)
import Domain.Storage.Discovery (LeaseScope (..), mkDiscoveryLease)
import Infrastructure.Crypto.KeyStore (KeySlot (SigningKey), readKey)
import Infrastructure.Engine (SyncHandler (..))
import Infrastructure.Ipc.Message (ToEngine (..), encodeToEngine, maxMessage)
import Infrastructure.Lineage.Exchange (parcelLimit)
import Infrastructure.OpenBook
    ( OpenBook (..)
    , RevocationReview (..)
    , changePeerRole
    , devicesUsedBy
    , resolveConflict
    , revocationReview
    , revokeWithRotation
    , runUseCase
    , syncConflicts
    , syncCounts
    )
import Infrastructure.Storage.Discovery (loadLeaseAnnouncements, signLeaseAnnouncement)
import Infrastructure.Sync.Handler (bookSyncHandler)
import Infrastructure.Sync.Overview (unadoptedRelated)
import Query.SyncView (SyncCounts (..))
import Support.ApprovalBook (accepted, approvalBook, approvalKeys, approvalRoot, withApprovalBook)
import Support.Devices (Device (..), deliver, hasEverythingOf, join, lost, open, record, withThree)
import Support.Fixtures (expectJust, expectRight, mkId)
import Support.Store (testPeer)

import Domain.Actor.Registry qualified as Actor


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
                syncDrain ownerHandler
                syncDrain secondHandler
                second `hasEverythingOf` owner
        it "FR-MEM-003 失効した相手には、一覧・告知・原本・伝文を渡さず、接続を切る" $
            withThree \code owner second third -> do
                deliver id owner second
                deliver id owner third
                session <- open owner
                _ <- revokeWithRotation session (Id (devicePeer third)) lost Nothing code >>= accepted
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
        it "FR-EYR-133 失効した端末が書いた記録を見直しの一覧に並べる" $
            withThree \code owner _ third -> do
                record third
                deliver id third owner
                session <- open owner
                _ <- revokeWithRotation session (Id (devicePeer third)) lost Nothing code >>= accepted
                review <-
                    revocationReview
                        (deviceKeys owner)
                        (deviceRoot owner)
                        (devicePeer owner)
                        (devicePeer third)
                        Nothing
                        >>= expectRight "見直しの一覧"
                reviewRecords review `shouldSatisfy` (not . null)
                reviewDevices review `shouldBe` []
        it "FR-EYR-133 最後に信頼できる時点を指定すると、その祖先の記録は見直しから外れる" $
            withThree \code owner _ third -> do
                record third
                deliver id third owner
                earlier <-
                    revocationReview
                        (deviceKeys owner)
                        (deviceRoot owner)
                        (devicePeer owner)
                        (devicePeer third)
                        Nothing
                        >>= expectRight "見直しの一覧"
                trusted <-
                    expectJust "信頼できる時点の記録" $
                        case reviewRecords earlier of
                            (tx, _) : _ -> Just tx
                            [] -> Nothing
                record third
                deliver id third owner
                session <- open owner
                _ <-
                    revokeWithRotation session (Id (devicePeer third)) lost (Just trusted) code
                        >>= accepted
                -- 指定しなくても、失効の記録に残した信頼できる時点で絞る
                review <-
                    revocationReview
                        (deviceKeys owner)
                        (deviceRoot owner)
                        (devicePeer owner)
                        (devicePeer third)
                        Nothing
                        >>= expectRight "見直しの一覧"
                reviewTrusted review `shouldBe` Just trusted
                map fst (reviewRecords review) `shouldSatisfy` (trusted `notElem`)
                reviewRecords review `shouldSatisfy` (not . null)
                -- 最新の記録まで信頼すれば、その祖先も含めて見直しは空になる
                latest <-
                    expectJust "最新の記録" $
                        case reviewRecords review of
                            (tx, _) : _ -> Just tx
                            [] -> Nothing
                settled <-
                    revocationReview
                        (deviceKeys owner)
                        (deviceRoot owner)
                        (devicePeer owner)
                        (devicePeer third)
                        (Just (displayId latest))
                        >>= expectRight "見直しの一覧"
                reviewRecords settled `shouldBe` []
                unknown <-
                    revocationReview
                        (deviceKeys owner)
                        (deviceRoot owner)
                        (devicePeer owner)
                        (devicePeer third)
                        (Just "00000000")
                unknown `shouldSatisfy` either (const True) (const False)
        it "FR-EYR-133 失効した端末が登録した端末と利用者を見直しの一覧に並べる" $
            withThree \code owner _ third -> do
                raised <- open owner
                _ <- changePeerRole raised (Id (devicePeer third)) Owner >>= accepted
                deliver id owner third
                fourth <- join third (deviceRoot third <> "-fourth")
                session <- open third
                _ <-
                    runUseCase
                        session
                        (\env st -> registerActor env st "added-by-third" Actor.Member)
                        >>= accepted
                deliver id third owner
                ownerSession <- open owner
                _ <- revokeWithRotation ownerSession (Id (devicePeer third)) lost Nothing code >>= accepted
                review <-
                    revocationReview
                        (deviceKeys owner)
                        (deviceRoot owner)
                        (devicePeer owner)
                        (devicePeer third)
                        Nothing
                        >>= expectRight "見直しの一覧"
                reviewDevices review `shouldContain` [devicePeer fourth]
                reviewUsers review `shouldContain` ["added-by-third"]
        it "FR-EYR-133 採用されていない主体は関係する端末の見直しにだけ並ぶ" do
            let
                mine = mkId 1
                theirs = mkId 2
                enrolledByMine = (mine, 0, [mkId 3, mkId 4])
                usedByMine = (mkId 5, 1, [mine, mkId 6])
                recoveredMine = (mkId 7, 2, [mkId 8, mkId 9])
                unrelated = (theirs, 0, [mkId 10, mkId 11])
                all' = [enrolledByMine, usedByMine, recoveredMine, unrelated]
            unadoptedRelated (Set.singleton mine) (Set.singleton (mkId 8)) all'
                `shouldBe` [enrolledByMine, usedByMine, recoveredMine]
            unadoptedRelated (Set.singleton theirs) Set.empty all'
                `shouldBe` [unrelated]
        it "利用者を外しても残る端末を、その利用者が書いた記録から並べる" $
            withThree \code owner _ third -> do
                record third
                deliver id third owner
                actor <-
                    expectJust "利用者" (claimedActor (deviceActor owner))
                used <-
                    devicesUsedBy (deviceKeys owner) (deviceRoot owner) (devicePeer owner) actor
                used `shouldContain` [Id (devicePeer third)]
                session <- open owner
                _ <- revokeWithRotation session (Id (devicePeer third)) lost Nothing code >>= accepted
                remaining <-
                    devicesUsedBy (deviceKeys owner) (deviceRoot owner) (devicePeer owner) actor
                remaining `shouldNotContain` [Id (devicePeer third)]
        it "FR-DST-008 FR-SYN-009 競合を示し、残す系列を選んで解決でき、件数にも出る" $
            withThree \_ owner second third -> do
                deliver id owner second
                ownerSession <- open owner
                _ <-
                    runUseCase ownerSession (\env st -> addSubaccount env st (AddSubaccountRequest "1012" "03" "みずほ銀行"))
                        >>= accepted
                secondSession <- open second
                _ <-
                    runUseCase
                        secondSession
                        (\env st -> addSubaccount env st (AddSubaccountRequest "1012" "03" "三井住友銀行"))
                        >>= accepted
                deliver id owner second
                deliver id second owner
                counts <- syncCounts (deviceKeys owner) (deviceRoot owner) (devicePeer owner)
                countsConflict counts `shouldBe` Just True
                countsConflictTips counts `shouldBe` 2
                found <-
                    syncConflicts (deviceKeys owner) (deviceRoot owner) (devicePeer owner)
                        >>= expectRight "競合"
                        >>= expectJust "競合がある"
                let
                    tips = toList (conflictTips (fst found))
                length tips `shouldBe` 2
                session <- open owner
                keep <-
                    expectJust "自端末の末端" $
                        case filter (`elem` openedTips session) tips of
                            tip : _ -> Just tip
                            [] -> Nothing
                resolveConflict
                    (deviceKeys owner)
                    (deviceRoot owner)
                    (devicePeer owner)
                    (deviceActor owner)
                    (devicePresence owner)
                    keep
                    "自端末の系列を残す"
                    `shouldReturn` Right []
                resolvedCounts <- syncCounts (deviceKeys owner) (deviceRoot owner) (devicePeer owner)
                countsConflict resolvedCounts `shouldBe` Just False
                deliver id owner second
                secondCounts <- syncCounts (deviceKeys second) (deviceRoot second) (devicePeer second)
                countsConflict secondCounts `shouldBe` Just False
                -- 証言がそろっていない間は、未同期を零と言わない
                countsUnsynced secondCounts `shouldBe` Nothing
                deliver id owner third
                deliver id second owner
                deliver id third owner
                settledCounts <- syncCounts (deviceKeys owner) (deviceRoot owner) (devicePeer owner)
                countsUnsynced settledCounts `shouldBe` Just 0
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
