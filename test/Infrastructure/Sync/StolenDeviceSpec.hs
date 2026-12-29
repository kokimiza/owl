-- | 端末が盗まれたときの失効と、復旧コードによる復旧（設計書 6.22.2・9.8.4・9.8.5）。攻撃は、盗まれた端末の鍵で書いた記録として再現する。
module Infrastructure.Sync.StolenDeviceSpec (spec) where

import Control.Monad (when)
import Data.Foldable (for_, traverse_)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (find)
import Data.Maybe (isJust)
import Eyrie (localStore)
import Test.Hspec

import Application.Command.Actor.Manage (registerActor)
import Application.Command.Membership.RecordDataKeyRotation (recordDataKeyRotation)
import Application.Command.Membership.RevokePeer (revokePeer)
import Application.Port.Membership.RecordDataKeyRotation (RecordDataKeyRotationRequest (..))
import Application.Port.Membership.RevokePeer (RevokePeerRequest (..))
import Domain.Actor.Registry (actorName, findAllActors)
import Domain.Book (bookActors, bookMembership)
import Domain.Membership (MemberRole (..), currentMember)
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Id (Id (..))
import Infrastructure.Engine.Types (SyncHandler (..))
import Infrastructure.Lineage.Exchange (answering, greeting, receiving, settling)
import Infrastructure.OpenBook
import Infrastructure.OpenBook.Session.Lineage (deskFor, recordFolder)
import Infrastructure.Sync.Handler (bookSyncHandler)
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
                _ <- revokeWithRotation session (Id (devicePeer third)) lost Nothing code >>= accepted
                traverse_ (\from -> deliver id from second) (order [third, owner])
                map quarantinedReason <$> listQuarantine (deviceRoot second) `shouldReturn` []
                membership <- bookMembership . openedState <$> open second
                isJust (currentMember (Id (devicePeer third)) membership) `shouldBe` False
                -- 新しい鍵も届いていて、書ける
                record second
    for_ [("before", id), ("after", reverse)] \(name, order) ->
        it
            ( "CR4 FR-MEM-004 writes nothing with a key a stolen owner handed out "
                <> name
                <> " its revocation arrived"
            )
            $ withThree \code owner second third -> do
                raised <- open owner
                _ <- changePeerRole raised (Id (devicePeer third)) Owner >>= accepted
                traverse_ (deliver id owner) [second, third]
                -- 盗まれた端末は、失効と並行して鍵を更新し、自分も持つ鍵を配る
                stolen <- open third
                _ <-
                    runUseCase stolen (\env st -> recordDataKeyRotation env st (RecordDataKeyRotationRequest 2))
                        >>= accepted
                session <- open owner
                _ <- revokeWithRotation session (Id (devicePeer third)) lost Nothing code >>= accepted
                traverse_ (\from -> deliver id from second) (order [third, owner])
                settle second
                record second
                -- 盗まれた端末には渡さない。新しい記録は読めない
                handler <-
                    bookSyncHandler
                        (deviceKeys second)
                        (deviceRoot second)
                        (devicePeer second)
                        (deviceActor second)
                syncAuthenticated handler (devicePeer third) `shouldReturn` Nothing
                -- 伝文を直接渡しても、盗まれた端末の知る鍵では読めない
                secondBook <- open second
                thirdBook <- open third
                book <- expectJust "a book" (openedRepository secondBook)
                secondLineage <- expectJust "a record" (openedLineage secondBook)
                thirdLineage <- expectJust "a record" (openedLineage thirdBook)
                let
                    secondDesk = deskFor (deviceKeys second) (devicePeer second) book
                    thirdDesk = deskFor (deviceKeys third) (devicePeer third) book
                    at = localStore (recordFolder (deviceRoot third))
                hello <- greeting thirdDesk thirdLineage >>= accepted
                parcels <- newIORef []
                _ <-
                    answering
                        secondDesk
                        secondLineage
                        (Id (devicePeer owner))
                        hello
                        (\parcel -> modifyIORef' parcels (<> [parcel]))
                        >>= accepted
                offered <- readIORef parcels
                received <-
                    foldl'
                        (\lineage parcel -> lineage >>= \held -> receiving thirdDesk at held parcel >>= accepted)
                        (pure thirdLineage)
                        offered
                _ <- settling thirdDesk at received
                mine <- tipsOf second
                theirs <- tipsOf third
                theirs `shouldNotBe` mine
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
                    runUseCase
                        stolen
                        (\env st -> revokePeer env st (RevokePeerRequest (Id (devicePeer owner)) lost Nothing 2))
                        >>= accepted
                when answered do
                    session <- open owner
                    _ <- revokeWithRotation session (Id (devicePeer third)) lost Nothing code >>= accepted
                    pure ()
                traverse_ (\from -> deliver id from second) [third, owner]
                (replacement, keysPending) <- recoveredFrom code second
                keysPending `shouldBe` Nothing
                when answered do
                    -- 互いの失効は自動では統合しない。復旧した端末が、自分の枝を残して解決する
                    conflicts <-
                        syncConflicts
                            (deviceKeys replacement)
                            (deviceRoot replacement)
                            (devicePeer replacement)
                            >>= accepted
                    report <- expectJust "a conflict" conflicts
                    session <- open replacement
                    ours <-
                        expectJust "the branch with the recovery" $
                            find (`elem` conflictTips (fst report)) (openedTips session)
                    resolveConflict
                        (deviceKeys replacement)
                        (deviceRoot replacement)
                        (devicePeer replacement)
                        (declaredUser "owner")
                        (devicePresence replacement)
                        ours
                        "復旧した系列を残す"
                        >>= either (fail . show) (const (pure ()))
                record replacement
                membership <- bookMembership . openedState <$> open replacement
                [isJust (currentMember (Id (devicePeer d)) membership) | d <- [replacement, owner, second, third]]
                    `shouldBe` [True, False, False, False]
    it
        "FR-EYR-115 復旧を書いた分岐を解決で捨てても、復旧の効果は外れない"
        $ withThree \code owner second third -> do
            raised <- open owner
            _ <- changePeerRole raised (Id (devicePeer third)) Owner >>= accepted
            traverse_ (deliver id owner) [second, third]
            stolen <- open third
            _ <-
                runUseCase
                    stolen
                    (\env st -> revokePeer env st (RevokePeerRequest (Id (devicePeer owner)) lost Nothing 2))
                    >>= accepted
            session <- open owner
            _ <- revokeWithRotation session (Id (devicePeer third)) lost Nothing code >>= accepted
            traverse_ (\from -> deliver id from second) [third, owner]
            earlier <- openedTips <$> open second
            (replacement, keysPending) <- recoveredFrom code second
            keysPending `shouldBe` Nothing
            conflicts <-
                syncConflicts
                    (deviceKeys replacement)
                    (deviceRoot replacement)
                    (devicePeer replacement)
                    >>= accepted
            report <- expectJust "a conflict" conflicts
            recovered <-
                expectJust "the recovery record" $
                    find (`notElem` earlier) (conflictTips (fst report))
            -- 復旧を書いていない側を残して解決する。支配イベントの効果は残るはずである
            other <-
                expectJust "the branch without the recovery" $
                    find
                        (\tip -> recovered `notElem` foldMap snd (filter ((== tip) . fst) (conflictBranches (fst report))))
                        (conflictTips (fst report))
            resolveConflict
                (deviceKeys replacement)
                (deviceRoot replacement)
                (devicePeer replacement)
                (declaredUser "owner")
                (devicePresence replacement)
                other
                "復旧していない系列を残す"
                >>= either (fail . show) (const (pure ()))
            record replacement
            membership <- bookMembership . openedState <$> open replacement
            [isJust (currentMember (Id (devicePeer d)) membership) | d <- [replacement, owner, second, third]]
                `shouldBe` [True, False, False, False]
    it
        "FR-MEM-003 a stolen owner does not take the book back with the recovery code that was already used"
        $ withThree \code stolen _ _ -> do
            (replacement, keysPending) <- recoveredFrom code stolen
            keysPending `shouldBe` Nothing
            -- 盗まれた端末の写しから、使用済みの復旧コードで、新しい端末として登録し直す
            let
                copied = stolen {deviceRoot = deviceRoot stolen <> "-copied"}
            copyDirectory (deviceRoot stolen) (deviceRoot copied)
            (theirs, _) <- recoveredFrom code copied
            handler <-
                bookSyncHandler
                    (deviceKeys replacement)
                    (deviceRoot replacement)
                    (devicePeer replacement)
                    (deviceActor replacement)
            theirsHandler <-
                bookSyncHandler
                    (deviceKeys theirs)
                    (deviceRoot theirs)
                    (devicePeer theirs)
                    (deviceActor theirs)
            hello <-
                syncAuthenticated theirsHandler (devicePeer replacement)
                    >>= expectJust "a greeting"
            (parcels, cut) <- syncGreeting handler (devicePeer theirs) hello
            parcels `shouldBe` []
            cut `shouldBe` False
            membership <- bookMembership . openedState <$> open replacement
            [isJust (currentMember (Id (devicePeer d)) membership) | d <- [replacement, theirs]]
                `shouldBe` [True, False]
    for_ [("bookkeeper", \_ second -> second), ("owner", const)] \(role, pick) ->
        it
            ( "MB2 AU5 a stolen "
                <> role
                <> "'s device does not register an owner among the users without a passkey or the recovery code"
            )
            $ withThree \_ owner second third -> do
                deliver id owner second
                stolen <- open (pick owner second)
                _ <-
                    runUseCase
                        stolen {openedPresence = Nothing}
                        (\env st -> registerActor env st "stranger" Actor.Owner)
                deliver id (pick owner second) third
                registry <- bookActors . openedState <$> open third
                map actorName (foldMap findAllActors registry) `shouldNotContain` ["stranger"]
    it "9.8.5 FR-MEM-003 opens a book with the recovery code when other devices have written in it" $
        withThree \code owner second third -> do
            deliver id owner second
            traverse_ record [second, third]
            traverse_ (\from -> deliver id from owner) [second, third]
            settle owner
            (replacement, keysPending) <- recoveredFrom code owner
            keysPending `shouldBe` Nothing
            record replacement
    it "FR-EYR-133 採用されていない主体は実際の競合履歴でも関係する端末にだけ並ぶ" $
        withThree \code owner second third -> do
            deliver id owner second
            (replacement, _) <- recoveredFrom code owner
            -- 同じ端末が、もう一方の複製からも並行して復旧する（復旧コードの競合する使用）
            let
                otherRoot = deviceRoot second <> "-replacement"
            copyDirectory (deviceRoot second) otherRoot
            recovering <-
                openForRecovery
                    (deviceKeys replacement)
                    (devicePeer replacement)
                    (declaredUser "owner")
                    otherRoot
                    code
                    >>= accepted
            _ <- recoverOwnership recovering code Nothing >>= accepted
            traverse_
                ( \part ->
                    copyDirectory
                        (recordFolder otherRoot <> "/" <> part)
                        (recordFolder (deviceRoot replacement) <> "/" <> part)
                )
                ["commits", "packs", "witnesses", "attached", "refused", "waiting"]
            forReplacement <-
                revocationReview
                    (deviceKeys replacement)
                    (deviceRoot replacement)
                    (devicePeer replacement)
                    (devicePeer replacement)
                    Nothing
                    >>= either (fail . show) pure
            reviewUnadopted forReplacement `shouldSatisfy` (not . null)
            forThird <-
                revocationReview
                    (deviceKeys replacement)
                    (deviceRoot replacement)
                    (devicePeer replacement)
                    (devicePeer third)
                    Nothing
                    >>= either (fail . show) pure
            reviewUnadopted forThird `shouldBe` []
