-- | 並行して二度使われた招待の警告と、本人のパスキーだと確かめた記録（eyrie の設計書 8.11）。
module Domain.Book.Step.JoiningSpec (spec) where

import Data.Foldable (for_)
import Test.Hspec

import Data.Map.Strict qualified as Map

import Domain.Actor.Registry
    ( ActorError (..)
    , ActorEvent (..)
    , InvitationFlaw (..)
    , NewCredential (..)
    )
import Domain.Authority
import Domain.Authority.Carried (Basis (..))
import Domain.Book
import Domain.Book.Step
import Domain.Book.Step.Joining
import Domain.Event
import Support.AppFixtures (bookCreated)
import Support.Fixtures
import Support.Personnel


spec :: Spec
spec = describe "二度使われた招待" do
    created <- runIO bookCreated
    let
        start' = settledBook created
        known = [0 .. 3]
        inviting = written start' 10 known approved [welcoming 70 bob]
        open = start' <> [inviting]
        invited = (Enrolled 10 0, Invitation bob (mkId 70))
        uses' n name = written open n (10 : known) [invited] (joining 70 bob name)
        mine = uses' 11 "本人"
        stranger = uses' 12 "覚えなし"
        both = open <> [mine, stranger]
        onto history n seen who = written history n (seen <> (10 : known)) who
        directoryAfter history = either (fail . show) (pure . judgedDirectory) (putAll history nothingJudged history)
        warned history = do
            directory <- directoryAfter history
            pure
                ( fmap
                    (fmap (newCredentialId . snd))
                    (doubleJoinings (standing (basisAfter history (map number history) approved)) directory)
                )
        stopping name = [ActorEvent (CredentialRevoked bob (keyNamed name) why)]
        doubled = Map.singleton (mkId 70) (Map.fromList [(11, keyNamed "本人"), (12, keyNamed "覚えなし")])

    describe "警告" do
        it "使われていないか、一度だけ使われた招待は、警告しない" $
            for_ [open, open <> [mine]] \history -> warned history `shouldReturn` Map.empty

        it "二度の使用がどちらも残っていれば、使った記録とパスキーを並べて警告する" $
            warned both `shouldReturn` doubled

        it "覚えのないパスキーを止めるまで消えない。本人だと確かめても、招待を取り消しても、ほかのパスキーを止めても残る" do
            let
                after' events = both <> [onto both 13 [11, 12] approved events]
            for_ [[confirming "本人"], [ActorEvent (CredentialRevoked bob bobKey why)], [invite 90]] \events ->
                warned (after' events) `shouldReturn` doubled
            warned (after' (stopping "覚えなし")) `shouldReturn` Map.empty

        it "招いた利用者を外せば、どちらのパスキーも使えないので消える" $
            warned (both <> [onto both 13 [11, 12] approved [ActorEvent (ActorRetired bob why)]])
                `shouldReturn` Map.empty

    describe "本人のパスキーだと確かめた記録" do
        let
            history = open <> [mine]
            try seen who events = do
                judged <- either (fail . show) pure (putAll history nothingJudged history)
                pure (() <$ put history judged (onto history 13 seen who events))
            unknown = Left (NotAllowed [BookActorError (InvitationInvalid InvitationUnknown)])
        it "Owner の端末と Owner のパスキーで書ける" $
            try [11] approved [confirming "本人"] `shouldReturn` Right ()
        it "承認が任意の帳簿でも、どちらかが欠ければ断る" $
            for_
                [ ([thePhone], LacksPermission Approve)
                , ([thePhone, asBob, bobSigns], LacksPermission Approve)
                , ([theLaptop, asAlice, aliceSigns], LacksPermission Manage)
                ]
                \(who, missing) -> try [11] who [confirming "本人"] `shouldReturn` Left missing
        it "見ていない使用と、その招待で足していないパスキーは、確かめたと書けない" do
            try [] approved [confirming "本人"] `shouldReturn` unknown
            try [11] approved [confirming "bob"] `shouldReturn` unknown
        it "止めたパスキーは、確かめたと書けない" $ do
            let
                stopped = onto history 13 [11] approved (stopping "本人")
                whole = history <> [stopped]
            judged <- either (fail . show) pure (putAll whole nothingJudged whole)
            (() <$ put whole judged (onto whole 14 [11, 13] approved [confirming "本人"]))
                `shouldBe` Left (NotAllowed [BookActorError (UnknownCredential (keyNamed "本人"))])
    where
        confirming name = ActorEvent (ActorJoiningConfirmed (mkId 70) (keyNamed name) why)
