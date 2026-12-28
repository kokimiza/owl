-- | 承認できる Owner がいなくなった帳簿を、復旧コードで立て直す（eyrie の設計書 11.2）。
module Domain.Book.Step.RestorationSpec (spec) where

import Control.Monad (foldM)
import Data.Foldable (for_)
import Test.Hspec

import Domain.Actor.Registry
    ( ActorError (..)
    , ActorEvent (..)
    , ActorId
    , ActorRole (..)
    , ApprovalPolicy (..)
    )
import Domain.Authority (Subject (..))
import Domain.Book
import Domain.Book.Step
import Domain.Event
import Support.AppFixtures (bookCreated)
import Support.Fixtures
import Support.Personnel


spec :: Spec
spec = describe "復旧コードでの、Owner の立て直し" do
    created <- runIO bookCreated
    let
        carol, dave :: ActorId
        carol = mkId 13
        dave = mkId 14
        settled = settledBook created
        record above n known who events = above <> [written above n known who events]
        -- 承認を必須にし、二人目の Owner を登録する
        twoOwners =
            record
                (record settled 10 [0 .. 3] approved [ActorEvent (ApprovalPolicyChanged ApprovalRequired)])
                11
                (10 : [0 .. 3])
                approved
                [ActorEvent (ActorRegistered carol "carol" Owner), addKey carol "carol"]
        everyone = [0 .. 3] <> [10, 11]
        asCarol =
            [thePhone, (Enrolled 11 0, Person carol Owner), (Enrolled 11 1, Passkey carol (keyNamed "carol"))]
        -- 二人が互いを知らずに、相手を Owner でなくする
        ownerless =
            record
                (record twoOwners 12 everyone approved [ActorEvent (ActorRoleChanged carol Member)])
                13
                everyone
                asCarol
                [ActorEvent (CredentialRevoked alice aliceKey why)]
        after' = everyone <> [12, 13]
        withCode = [(Enrolled person 0, RecoveryKey)]
        restoring = written ownerless 20 after' withCode
        bobAgain =
            [ ActorEvent (ActorRoleChanged bob Owner)
            , ActorEvent (ActorCredentialsReset bob [bobKey])
            , addKey bob "new"
            ]
        newcomer = [ActorEvent (ActorRegistered dave "dave" Owner), addKey dave "dave"]
        judgedAfter = unwrap' . putAll ownerless nothingJudged
        unwrap' = either (fail . show) pure
        try r = do
            judged <- judgedAfter ownerless
            pure (() <$ put ownerless judged r)
        refused = Left (NotAllowed [BookActorError RecoveryNotAuthorized])
        -- 並行した記録との、二つの順
        beside others r = do
            judged <- judgedAfter ownerless
            let
                known = ownerless <> others
                adding' = foldM (put known)
            pure
                [ () <$ (adding' judged others >>= \j -> put known j r)
                , () <$ (put known judged r >>= \j -> adding' j others)
                ]

    it "FR-ACT-007 利用者の降格とパスキーの停止が並行して Owner がいなくなっても、一人を Owner に戻せる" $
        for_ [bobAgain, newcomer] \events ->
            try (restoring events) `shouldReturn` Right ()

    it "FR-ACT-007 戻せるのは一人だけで、そのパスキーを同じ記録で一つだけ足す" $
        for_
            [ bobAgain <> newcomer
            , [ActorEvent (ActorRegistered dave "dave" Owner)]
            , newcomer <> [addKey dave "second"]
            , newcomer <> [addKey bob "second"]
            , [addKey bob "second"]
            ]
            \events -> try (restoring events) `shouldReturn` refused

    it "FR-ACT-007 前のパスキーを残したまま、Owner に戻せない" $
        try (restoring [ActorEvent (ActorRoleChanged bob Owner), addKey bob "new"]) `shouldReturn` refused

    it "FR-ACT-007 並行して別の Owner が現れていたら、競合として人が選ぶ" do
        let
            another = written ownerless 21 everyone approved newcomer
        beside [another] (restoring bobAgain) `shouldReturn` [Left OwnerRemains, Right ()]

    it "FR-ACT-007 並行して現れた Owner が、パスキーを持たないか、もう止められていれば、立て直せる" do
        let
            keyless = written ownerless 21 everyone approved [ActorEvent (ActorRegistered dave "dave" Owner)]
            another = written ownerless 21 everyone approved newcomer
            above = ownerless <> [another]
            stopped =
                written
                    above
                    22
                    (21 : everyone)
                    approved
                    [ActorEvent (CredentialRevoked dave (keyNamed "dave") why)]
        beside [keyless] (restoring bobAgain) `shouldReturn` [Right (), Right ()]
        beside [another, stopped] (restoring bobAgain) `shouldReturn` [Right (), Right ()]

    it "FR-ACT-007 並行した立て直しを当てた状態は、順によらない" do
        judged <- judgedAfter ownerless
        let
            keyless = written ownerless 21 everyone approved [ActorEvent (ActorRegistered dave "dave" Owner)]
            r = restoring bobAgain
        one <- unwrap' (putAll ownerless judged [keyless, r])
        other <- unwrap' (putAll ownerless judged [r, keyless])
        one `shouldBe` other

    it "FR-ACT-007 使える Owner がいるときは、これまでどおり、その Owner のパスキーだけを作り直せる" do
        judged <- judgedAfter twoOwners
        let
            resetting = written twoOwners 20 everyone withCode
            attempt events = () <$ put twoOwners judged (resetting events)
        attempt [ActorEvent (ActorCredentialsReset alice [aliceKey]), addKey alice "new"]
            `shouldBe` Right ()
        attempt newcomer `shouldBe` Left OwnerRemains
