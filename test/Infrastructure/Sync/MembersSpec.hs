{- | 3 台以上の帳簿の同期（設計書 9.8.3・9.11.4）。

ペアリングに立ち会わなかった端末は、後から加わった端末の署名公開鍵と、更新された暗号鍵を、同期で届いた記録だけから
受け取る。各端末は別々の帳簿のフォルダと鍵の置き場を持ち、参加・失効・受信は本物の経路を通る（hushway は使わない）。
-}
module Infrastructure.Sync.MembersSpec (spec) where

import Data.Foldable (for_, traverse_)
import Data.List (sort, sortOn)
import Data.Maybe (isJust)
import System.Directory (createDirectory, removeDirectory)
import System.FilePath ((</>))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Set qualified as Set

import Application.Command.Fact.RecordFact (recordFact)
import Domain.Book (bookMembership)
import Domain.Book.Merge (quietRoundsFor)
import Domain.Membership (MemberRole (..), currentMember)
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Id (Id (..))
import Infrastructure.OpenBook
import Infrastructure.Store.Manifest (manifestPath)
import Infrastructure.Sync.Store
import Query.SyncView (SyncCounts (..))
import Support.ApprovalBook (accepted)
import Support.Devices
import Support.Fixtures (expectJust)
import Support.TempDir (copyDirectory, withTempDir)


spec :: Spec
spec = parallel $ describe "FR-SYN-005 FR-SYN-006 3 台以上の構成員と鍵" do
    it "accepts the Txs of a device that joined later, whose pairing this device did not attend" $
        withThree \_ _ second third -> do
            record third
            deliver id third second
            second `hasEverythingOf` third
    it "promotes a chain of registrations completely whichever object arrives last" $
        withThree \_ owner second _ -> do
            deliver reverse owner second
            second `hasEverythingOf` owner
    it "FR-MEM-004 reads the records written with the key renewed at a revocation" $
        withThree \code owner second third -> do
            deliver id owner second
            session <- open owner
            _ <- revokeWithRotation session (Id (devicePeer third)) lost code >>= accepted
            record owner
            deliver id owner second
            second `hasEverythingOf` owner
            -- 新しい鍵で自分も書ける
            record second
    for_ [("in order", id), ("in reverse", reverse)] \(name, order) ->
        it ("FR-MEM-004 can write at once after a revocation whose Tx and new key arrived " <> name) $
            withThree \code owner second third -> do
                deliver id owner second
                session <- open owner
                _ <- revokeWithRotation session (Id (devicePeer third)) lost code >>= accepted
                deliver order owner second
                record second
                deliver id second owner
                owner `hasEverythingOf` second
    it
        "NFR-REL-001 takes in the renewed key later when it stopped between storing the key and adopting it"
        $ withThree \code owner second third -> do
            deliver id owner second
            session <- open owner
            _ <- revokeWithRotation session (Id (devicePeer third)) lost code >>= accepted
            deliver id owner second
            -- 正本には鍵の配布があるのに、鍵の置き場には新しい鍵がない
            interrupted <- withoutNewKeys (deviceKeys second)
            let
                stopped = second {deviceKeys = interrupted}
            record owner
            deliver id owner stopped
            stopped `hasEverythingOf` owner
            record stopped
    it
        "CR4 FR-MEM-004 NFR-SEC-016 records nothing with the old key while the renewed one has not arrived"
        $ withThree \code owner second third -> do
            deliver id owner second
            session <- open owner
            _ <- revokeWithRotation session (Id (devicePeer third)) lost code >>= accepted
            earlier <- syncInventory (deviceRoot second)
            deliverWhere (not . isKeyEnvelope) owner second
            -- 鍵の更新の記録は届いたが、新しい鍵はまだない
            blocked <- open second
            refused <- runUseCase blocked \env st -> recordFact env st purchaseRequest
            either Just (const Nothing) refused `shouldBe` Just (NotSaved (StoreFailed RenewedKeyNotArrived))
            untouched <- filter (`notElem` earlier) <$> syncInventory (deviceRoot second)
            offered <- syncInventory (deviceRoot owner)
            filter (`notElem` offered) untouched `shouldBe` []
            -- 鍵が届けば、記録も Manifest も新しい鍵で書く
            deliverWhere isKeyEnvelope owner second
            record second
            later <- filter (`notElem` earlier) <$> syncInventory (deviceRoot second)
            received <- syncInventory (deviceRoot owner)
            versions <- traverse (keyVersionOf second) (filter (`notElem` received) later)
            versions `shouldSatisfy` (not . null)
            versions `shouldSatisfy` all (== 2)
            manifestVersion <- manifestOf second >>= expectJust "a manifest" >>= keyVersionIn . snd
            manifestVersion `shouldBe` 2
    it
        "CR4 FR-DST-011 does not resolve a conflict with the old key while the renewed one has not arrived"
        $ withThree \code owner second third -> do
            deliver id owner second
            record second
            mine <- open second
            session <- open owner
            _ <- revokeWithRotation session (Id (devicePeer third)) lost code >>= accepted
            deliverWhere (not . isKeyEnvelope) owner second
            branches <- tipsOf second
            length branches `shouldBe` 2
            resolved <-
                traverse
                    ( \t ->
                        resolveConflict
                            (deviceKeys second)
                            (deviceRoot second)
                            (devicePeer second)
                            (declaredUser "owner")
                            Nothing
                            t
                            "残す"
                    )
                    (take 1 (openedTips mine))
            resolved `shouldBe` [Left (ResolveNotSaved (StoreFailed RenewedKeyNotArrived))]
            tipsOf second `shouldReturn` branches
    it "9.8.5 FR-MEM-003 takes in the recovery written by a device that was not a member until then" $
        withThree \code owner second third -> do
            deliver id owner second
            replacement <- newDevice (deviceRoot owner <> "-replacement")
            copyDirectory (deviceRoot owner) (deviceRoot replacement)
            recovering <-
                openForRecovery
                    (deviceKeys replacement)
                    (devicePeer replacement)
                    (declaredUser "owner")
                    (deviceRoot replacement)
                    code
                    >>= accepted
            _ <- recoverOwnership recovering code Nothing >>= accepted
            deliver id replacement second
            membership <- bookMembership . openedState <$> open second
            [ isJust (currentMember (Id (devicePeer d)) membership)
              | d <- [replacement, owner, second, third]
              ]
                `shouldBe` [True, False, False, False]
            -- 復旧の後に加わった端末も、復旧の記録を読み、書いたものを渡せる
            newcomer <- join replacement (deviceRoot owner <> "-newcomer")
            record newcomer
            deliver id newcomer replacement
            replacement `hasEverythingOf` newcomer
    for_ [("one way", id), ("the other way", reverse)] \(name, order) ->
        it
            ("FR-SYN-005 reads the records of two devices that two owners admitted at once, " <> name <> " round")
            $ withThree \_ owner second third -> do
                raised <- open owner
                _ <- changePeerRole raised (Id (devicePeer third)) Owner >>= accepted
                traverse_ (deliver id owner) [second, third]
                mine <- join owner (deviceRoot owner <> "-mine")
                -- もう一方の系列は、先に役割を一度変えてから登録する（Epoch の番号がずれる）
                changing <- open third
                _ <- changePeerRole changing (Id (devicePeer second)) Viewer >>= accepted
                theirs <- join third (deviceRoot owner <> "-theirs")
                traverse_ record [mine, theirs]
                traverse_ (\from -> deliver id from second) (order [mine, theirs])
                map quarantinedReason <$> listQuarantine (deviceRoot second) `shouldReturn` []
    it "FR-DST-006 FR-DST-010 converges when the devices first merged different pairs of branches" $
        withThree \_ owner second third -> do
            deliver id owner second
            traverse_ record [owner, second, third]
            -- 端末 2 は自分と端末 3 の、端末 3 は自分と Owner の分岐を、それぞれ先に統合する
            deliver id third second
            deliver id owner third
            traverse_ settle [second, third]
            different <- (/=) <$> tipsOf second <*> tipsOf third
            different `shouldBe` True
            deliverAll [owner, second, third]
            traverse_ settle [owner, second, third]
            traverse_ (`hasEverythingOf` owner) [second, third]
            merged <- tipsOf owner
            length merged `shouldBe` 1
    it "FR-DST-010 makes one and the same merge once every branch has arrived, whatever the order" $
        withThree \_ owner second third -> do
            deliver id owner second
            traverse_ record [owner, second, third]
            recorded <- length <$> syncInventory (deviceRoot owner)
            deliverAll [owner, second, third]
            -- 受け取っている間は、途中の組み合わせを統合しない
            arrived <- length <$> syncInventory (deviceRoot owner)
            arrived `shouldBe` recorded + 2
            traverse_ settle [owner, second, third]
            traverse_ (`hasEverythingOf` owner) [second, third]
            merged <- tipsOf owner
            length merged `shouldBe` 1
    it "FR-DST-010 leaves the merge to the first device in turn, and takes over when it stays away" $
        withThree \_ owner second third -> do
            deliver id owner second
            traverse_ record [owner, second, third]
            deliverAll [owner, second, third]
            membership <- bookMembership . openedState <$> open owner
            let
                devices = [owner, second, third]
                rounds d = quietRoundsFor (Id (devicePeer d)) membership
                inTurn = sortOn rounds devices
                merges d = mergeInTurn (deviceKeys d) (deviceRoot d) (devicePeer d)
            map rounds inTurn `shouldBe` [1, 4, 7]
            -- 一巡だけ静かなら、先頭の端末だけが統合する
            traverse (`merges` 1) inTurn `shouldReturn` [True, False, False]
            tips <- traverse (fmap length . tipsOf) inTurn
            tips `shouldBe` [1, 3, 3]
            -- 先頭の統合が届かなければ、次の端末が自分の順番で統合する。同じ末端なので同じ統合になる
            traverse (`merges` 4) (drop 1 inTurn) `shouldReturn` [True, False]
            taken <- traverse tipsOf (take 2 inTurn)
            Set.size (Set.fromList taken) `shouldBe` 1
    it "FR-DST-010 FR-MEM-005 does not wait for the turn of a revoked device" $
        withThree \code owner second third -> do
            membership <- bookMembership . openedState <$> open owner
            let
                rounds state d = quietRoundsFor (Id (devicePeer d)) state
                (gone, stays) =
                    if rounds membership second < rounds membership third then (second, third) else (third, second)
            session <- open owner
            _ <- revokeWithRotation session (Id (devicePeer gone)) lost code >>= accepted
            remaining <- bookMembership . openedState <$> open owner
            sort (map (rounds remaining) [owner, stays]) `shouldBe` [1, 4]
    it "NFR-REL-001 tries the merge again when it could not be saved" $
        withThree \_ owner _ third -> do
            traverse_ record [owner, third]
            deliver id third owner
            let
                merge = mergeInTurn (deviceKeys owner) (deviceRoot owner) (devicePeer owner) 100
                lock = deviceRoot owner </> ".owl" </> "lock"
            createDirectory lock
            merge `shouldReturn` False
            removeDirectory lock
            merge `shouldReturn` True
            joined <- tipsOf owner
            length joined `shouldBe` 1
    it
        "FR-SYN-007 learns from another member that the whole device was rolled back, and recovers its records"
        $ withThree \_ owner second _ -> withTempDir \older -> do
            deliver id owner second
            record owner
            copyDirectory (deviceRoot owner) older
            oldKeys <- frozenCredentials owner
            record owner
            deliver id owner second
            (newest, _) <- manifestOf owner >>= expectJust "a manifest"
            exchangeManifests owner second `shouldReturn` Right True
            exchangeManifests second owner `shouldReturn` Right True
            suspicion owner `shouldReturn` Nothing
            -- 帳簿のフォルダも資格情報ストアも、前の時点に戻る
            let
                restored = owner {deviceRoot = older, deviceKeys = oldKeys}
            suspicion restored `shouldReturn` Nothing
            exchangeManifests second restored `shouldReturn` Right True
            suspicion restored `shouldReturn` Just (OlderThanSeen (newest - 1) newest)
            -- 失われた記録は同期で戻り、番号は使い直さない
            deliver id second restored
            restored `hasEverythingOf` second
            (renumbered, _) <- manifestOf restored >>= expectJust "a manifest"
            renumbered `shouldBe` newest + 1
            suspicion restored `shouldReturn` Nothing
            exchangeManifests restored second `shouldReturn` Right True
    it "FR-SYN-009 counts what the other members have not received from the manifests they sent" $
        withThree \_ owner second third -> do
            let
                devices = [owner, second, third]
                unsynced =
                    (\counts -> (countsUnsynced counts, countsUnsyncedAtLeast counts))
                        <$> syncCounts (deviceKeys owner) (deviceRoot owner) (devicePeer owner)
            deliverAll devices
            for_ [second, third] \member -> exchangeManifests member owner `shouldReturn` Right True
            unsynced `shouldReturn` (Just 0, 0)
            record owner
            unsynced `shouldReturn` (Nothing, 1)
    it "FR-SYN-004 keeps the accepted manifest of a member when a later one does not verify" $
        withThree \_ owner second _ -> do
            deliver id owner second
            (_, manifest) <- manifestOf owner >>= expectJust "a manifest"
            let
                receive = receiveManifest (deviceKeys second) (deviceRoot second) (devicePeer second) (devicePeer owner)
            receive manifest `shouldReturn` Right True
            receive (BS.init manifest) `shouldReturn` Right False
            BS.readFile (manifestPath (deviceRoot second) (devicePeer owner)) `shouldReturn` manifest
    it "FR-DST-006 a write made before the merge merges first instead of being refused" $
        withThree \_ owner _ third -> do
            traverse_ record [owner, third]
            deliver id third owner
            branches <- tipsOf owner
            length branches `shouldBe` 2
            record owner
            joined <- tipsOf owner
            length joined `shouldBe` 1
