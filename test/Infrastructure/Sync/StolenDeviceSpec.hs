-- | 端末が盗まれたときの失効と、復旧コードによる復旧（設計書 6.22.2・9.8.4・9.8.5）。攻撃は、盗まれた端末の鍵で書いた記録として再現する。
module Infrastructure.Sync.StolenDeviceSpec (spec) where

import Control.Monad (when)
import Data.Foldable (for_, traverse_)
import Data.List (find)
import Data.Maybe (isJust)
import Test.Hspec

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map

import Application.Command.Actor.Manage (registerActor)
import Application.Command.Fact.RecordFact (recordFact)
import Application.Command.Membership.RecordDataKeyRotation (recordDataKeyRotation)
import Application.Command.Membership.RevokePeer (revokePeer)
import Application.Port.Membership.RecordDataKeyRotation (RecordDataKeyRotationRequest (..))
import Application.Port.Membership.RevokePeer (RevokePeerRequest (..))
import Domain.Actor.Registry (actorName, findAllActors)
import Domain.Book (bookActors, bookMembership)
import Domain.Membership (MemberRole (..), currentMember)
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Id (Id (..))
import Infrastructure.Crypto.KeyStore (KeySlot (..), writeKey)
import Infrastructure.OpenBook
import Infrastructure.OpenBook.Peers.Rotation (distributeEnvelopes)
import Infrastructure.Store.Object (decodeObject)
import Infrastructure.Store.Tx (StoredBook (..), StoredTx (..), loadBook, storedTips)
import Infrastructure.Sync.Store
import Support.ApprovalBook (accepted)
import Support.Devices
import Support.Fixtures (expectJust)
import Support.TempDir (copyDirectory)

import Domain.Actor.Registry qualified as Actor


spec :: Spec
spec = parallel $ describe "FR-MEM-003 FR-MEM-004 9.8.5 端末の盗難と復旧" do
    for_ [("before", id), ("after", reverse)] \(name, order) ->
        it
            ( "MB7 CR4 a stolen device cannot undo its revocation by lowering the owner, arriving "
                <> name
                <> " it"
            )
            $ withThree \code owner second third -> do
                raised <- open owner
                _ <- changePeerRole raised (Id (devicePeer third)) Owner >>= accepted
                traverse_ (deliver id owner) [second, third]
                -- 盗まれた端末は、自分の失効を知らないふりをして、失効させた Owner の役割を下げる
                stolen <- open third
                _ <- changePeerRole stolen (Id (devicePeer owner)) Viewer >>= accepted
                session <- open owner
                _ <- revokeWithRotation session (Id (devicePeer third)) lost code >>= accepted
                traverse_ (\from -> deliver id from second) (order [third, owner])
                map quarantinedReason <$> listQuarantine (deviceRoot second) `shouldReturn` []
                membership <- bookMembership . openedState <$> open second
                isJust (currentMember (Id (devicePeer third)) membership) `shouldBe` False
                -- 新しい鍵も届いていて、書ける
                record second
    -- 今の鍵は番号で見分けるので、失効より先に届くと、まだ防げない（docs/known-issues.md）
    for_ [("before", id, xit), ("after", reverse, it)] \(name, order, example') ->
        example'
            ( "CR4 FR-MEM-004 writes nothing with a key a stolen owner handed out "
                <> name
                <> " its revocation arrived"
            )
            $ withThree \code owner second third -> do
                raised <- open owner
                _ <- changePeerRole raised (Id (devicePeer third)) Owner >>= accepted
                traverse_ (deliver id owner) [second, third]
                -- 盗まれた端末は、失効と同じ番号の版へ先に進め、自分の知る鍵を配る
                stolen <- open third
                (advanced, _) <-
                    runUseCase stolen (\env st -> recordDataKeyRotation env st (RecordDataKeyRotationRequest 2))
                        >>= accepted
                repository <- expectJust "the book" (openedRepository advanced)
                let
                    Id book = repository
                    known = BA.convert (BS.replicate 32 9)
                traverse_
                    (\slot -> writeKey (deviceKeys third) book (devicePeer third) slot known)
                    [DataKey 2, EvidenceKey 2]
                distributeEnvelopes advanced >>= accepted
                session <- open owner
                _ <- revokeWithRotation session (Id (devicePeer third)) lost code >>= accepted
                traverse_ (\from -> deliver id from second) (order [third, owner])
                earlier <- syncInventory (deviceRoot second)
                outcome <- open second >>= \b -> runUseCase b (\env st -> recordFact env st purchaseRequest)
                written <- filter (`notElem` earlier) <$> syncInventory (deviceRoot second)
                contents <-
                    traverse (\o -> syncObjectBytes (deviceRoot second) o >>= expectJust "an object") written
                readable <-
                    traverse (decodeObject (deviceKeys third) (devicePeer third) repository Nothing) contents
                (either show (const "saved") outcome, length [() | Right _ <- readable])
                    `shouldSatisfy` ((== 0) . snd)
    for_ [("alone", False), ("while the owner revoked it", True)] \(name, answered) ->
        it
            ("MB7 9.8.5 the recovery code brings the book back after a stolen owner revoked the owner " <> name)
            $ withThree \code owner second third -> do
                raised <- open owner
                _ <- changePeerRole raised (Id (devicePeer third)) Owner >>= accepted
                traverse_ (deliver id owner) [second, third]
                -- 盗まれた端末は、記録だけを書き、新しい鍵をだれにも配らない
                stolen <- open third
                _ <-
                    runUseCase stolen (\env st -> revokePeer env st (RevokePeerRequest (Id (devicePeer owner)) lost 2))
                        >>= accepted
                when answered do
                    session <- open owner
                    _ <- revokeWithRotation session (Id (devicePeer third)) lost code >>= accepted
                    pure ()
                traverse_ (\from -> deliver id from second) [third, owner]
                (replacement, keysPending) <- recoveredFrom code second
                isJust keysPending `shouldBe` answered
                when answered do
                    -- 互いの失効は自動では統合しない。復旧した端末が、自分の枝を残して解決し、鍵を更新する
                    stored <-
                        loadBook (deviceKeys replacement) (deviceRoot replacement) (devicePeer replacement) >>= accepted
                    ours <-
                        expectJust "the branch with the recovery" $
                            find (maybe False (isRecoveryTx . stxBody) . (`Map.lookup` storedTxs stored)) (storedTips stored)
                    resolveConflict
                        (deviceKeys replacement)
                        (deviceRoot replacement)
                        (devicePeer replacement)
                        (declaredUser "owner")
                        Nothing
                        ours
                        "復旧した系列を残す"
                        >>= either (fail . show) (const (pure ()))
                    resolved <- open replacement
                    _ <- rotateWithDistribution resolved code >>= accepted
                    pure ()
                record replacement
                membership <- bookMembership . openedState <$> open replacement
                [isJust (currentMember (Id (devicePeer d)) membership) | d <- [replacement, owner, second, third]]
                    `shouldBe` [True, False, False, False]
    -- 復旧しても Organization Root 鍵と復旧コードが変わらないので、まだ防げない（docs/known-issues.md）
    xit
        "FR-MEM-003 a stolen owner does not take the book back with the recovery code that was already used"
        $ withThree \code stolen _ _ -> do
            (replacement, keysPending) <- recoveredFrom code stolen
            keysPending `shouldBe` Nothing
            deliver id replacement stolen
            -- 盗まれた端末の写しから、使用済みの復旧コードで、新しい端末として登録し直す
            let
                copied = stolen {deviceRoot = deviceRoot stolen <> "-copied"}
            copyDirectory (deviceRoot stolen) (deviceRoot copied)
            (theirs, _) <- recoveredFrom code copied
            deliver id theirs replacement
            membership <- bookMembership . openedState <$> open replacement
            [isJust (currentMember (Id (devicePeer d)) membership) | d <- [replacement, theirs]]
                `shouldBe` [True, False]
    -- 承認が任意の間は、利用者の登録に端末の役割も、復旧コードかパスキーも求めないので、まだ防げない（docs/known-issues.md）
    for_ [("bookkeeper", \_ second -> second), ("owner", const)] \(role, pick) ->
        xit
            ( "MB2 AU5 a stolen "
                <> role
                <> "'s device does not register an owner among the users without a passkey or the recovery code"
            )
            $ withThree \_ owner second third -> do
                stolen <- open (pick owner second)
                _ <- runUseCase stolen (\env st -> registerActor env st "stranger" Actor.Owner)
                deliver id (pick owner second) third
                registry <- bookActors . openedState <$> open third
                map actorName (foldMap findAllActors registry) `shouldBe` []
    it "9.8.5 FR-MEM-003 opens a book with the recovery code when other devices have written in it" $
        withThree \code owner second third -> do
            deliver id owner second
            traverse_ record [second, third]
            traverse_ (\from -> deliver id from owner) [second, third]
            settle owner
            (replacement, keysPending) <- recoveredFrom code owner
            keysPending `shouldBe` Nothing
            record replacement
