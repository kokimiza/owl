-- | 利用者の招待・参加・取り消しを、保存して開き直すところまで通す（設計書 6.25.8、FR-ACT-009）。
module Infrastructure.OpenBook.InvitationSpec (spec) where

import Data.Foldable (for_)
import Data.Time.Clock (addUTCTime, getCurrentTime)
import Test.Hspec

import Data.Text qualified as T

import Application.Command.Actor.Manage
import Application.Command.Error (AppError (Rejected))
import Domain.Actor
import Domain.Book (BookError (BookActorError), bookActors, bookMembership)
import Domain.Membership (membershipOrganization)
import Domain.Shared.Actor (Actor (..), declaredUser)
import Domain.Shared.Id (Id (..))
import Infrastructure.OpenBook hiding (ApprovalRequired)
import Interface.Catalog.Language (Language (..))
import Interface.Presenter.Actor.Manage (presentInvitations)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Notice (Notice (..))
import Query.ActorView
import Support.ApprovalBook
import Support.Fixtures (assured, expectJust, reason)
import Support.PasskeyFixture
import Support.Store (memoryKeyStore, otherPeer)

import Domain.Membership qualified as Membership
import Support.Devices qualified as D


spec :: Spec
spec = describe "利用者の招待（6.25.8）" do
    it "AC-105 AU9 新しい利用者を登録して招き、本人のパスキーで参加する。開き直しても受け入れる" $
        withApprovalBook \given -> do
            (inviting, secret, invitation, bob) <- invitingBob given
            stateOf inviting `shouldReturn` [("Bob", AwaitingUse)]
            joined <- joinWith inviting secret invitation bob >>= accepted
            stateOf (fst joined) `shouldReturn` [("Bob", Used)]
            -- 開き直して、すべての署名・証明・招待を確かめ直す
            reopened <- openWith (approvalKeys given) (approvalRoot given)
            registry <- expectJust "the registry" (bookActors (openedState reopened))
            (map credentialId . findCredentials <$> findActor bob registry) `shouldBe` Just [bobKey]

    it "AU9 復旧後に開き直すと、未使用だった招待も無効と表示する" $
        withApprovalBook \given -> do
            (_, secret, invitation, bob) <- invitingBob given
            keys <- memoryKeyStore
            let
                owner = declaredUser "owner"
            opened <-
                openForRecovery keys otherPeer owner (approvalRoot given) (approvalCode given) >>= accepted
            _ <- recoverOwnership opened (approvalCode given) Nothing >>= accepted
            reopened <- openBook keys otherPeer owner (approvalRoot given) >>= accepted
            stateOf reopened `shouldReturn` [("Bob", InvitationInactive)]
            joinWith reopened secret invitation bob
                >>= (`shouldSatisfy` either (const True) (const False)) . fmap (const ())
            checked <- openBook keys otherPeer owner (approvalRoot given) >>= accepted
            (openedTxHistory checked == openedTxHistory reopened) `shouldBe` True

    it "AU9 失効した端末が発行した招待だけが無効になり、別の端末の招待で参加できる" $
        D.withThree \code owner _ issuer -> do
            initial <- D.open owner
            let
                target = Id (D.devicePeer issuer)
            _ <- changePeerRole initial target Membership.Owner >>= accepted
            D.deliver id owner issuer
            device <- D.open issuer
            (_, secret, invitation, bob) <- inviteFrom device "Bob"
            D.deliver id issuer owner
            current <- D.open owner
            (_, otherSecret, otherInvitation, carol) <- inviteFrom current "Carol"
            ready <- D.open owner
            _ <- revokeWithRotation ready target D.lost Nothing code >>= accepted
            reopened <- D.open owner
            views <- stateOf reopened
            views `shouldMatchList` [("Bob", InvitationInactive), ("Carol", AwaitingUse)]
            joinWith reopened secret invitation bob
                >>= (`shouldSatisfy` either (const True) (const False)) . fmap (const ())
            (joined, _) <- joinWith reopened otherSecret otherInvitation carol >>= accepted
            afterJoin <- stateOf joined
            afterJoin `shouldMatchList` [("Bob", InvitationInactive), ("Carol", Used)]

    it "AU9 登録と招待は、一つの記録になる" $
        withApprovalBook \given -> do
            (inviting, _, _, _) <- invitingBob given
            length (openedTxHistory inviting) `shouldBe` length (openedTxHistory (approvalBook given)) + 1

    it "AU9 取り消した招待では参加できず、理由が一覧に残る。Owner の承認が要る" $
        withApprovalBook \given -> do
            (inviting, secret, invitation, bob) <- invitingBob given
            let
                withdrawing env st = withdrawInvitation env st invitation why
            runUseCase inviting withdrawing
                >>= (`shouldSatisfy` either (const True) (const False)) . fmap (const ())
            (withdrawn, _) <- runUseCase (withPresence (approvalOwner given) inviting) withdrawing >>= accepted
            stateOf withdrawn `shouldReturn` [("Bob", WithdrawnFor why)]
            joinWith withdrawn secret invitation bob
                >>= (`shouldBe` Left (Refused (Rejected [BookActorError (InvitationInvalid InvitationWithdrawn)])))
                    . fmap (const ())

    it "FR-ACT-009 一覧は、招待・利用者・状態・期限を示し、秘密を含まない" $
        withApprovalBook \given -> do
            (inviting, secret, _, _) <- invitingBob given
            now <- getCurrentTime
            let
                views = invitationViews now (inactiveInvitations inviting) (openedState inviting)
                late =
                    invitationViews
                        (addUTCTime maxInvitationLength now)
                        (inactiveInvitations inviting)
                        (openedState inviting)
            map invitationViewProgress late `shouldBe` [Lapsed]
            for_ [English, Japanese] \lang -> do
                let
                    text = T.unlines (noticeLines (outcomeNotice (presentInvitations lang views)))
                    fields = T.words text
                take 2 fields `shouldSatisfy` \case
                    [invitation, name] -> "INV-" `T.isPrefixOf` invitation && name == "Bob"
                    _ -> False
                T.last (T.strip text) `shouldBe` 'Z'
                T.pack (show (invitationSecretBytes secret)) `shouldSatisfy` (not . (`T.isInfixOf` text))
    where
        why = reason "コードを別の人に送った"
        bobKey = assured (mkCredentialId "bob-credential")
        stateOf book = do
            now <- getCurrentTime
            pure
                [ (invitationViewActor v, invitationViewProgress v)
                | v <- invitationViews now (inactiveInvitations book) (openedState book)
                ]
        -- 承認を必須にした帳簿で、Owner が招く
        invitingBob given = inviteFrom (withPresence (approvalOwner given) (approvalBook given)) "Bob"
        inviteFrom issuer name = do
            now <- getCurrentTime
            secret <- newInvitationSecret
            (book, invitation) <-
                runUseCase
                    issuer
                    ( \env st ->
                        inviteNewActor env st name Member (addUTCTime maxInvitationLength now) (invitationKeyOf secret)
                    )
                    >>= accepted
            found <-
                expectJust "the invitation" (findInvitation invitation =<< bookActors (openedState book))
            pure (book {openedPresence = Nothing}, secret, invitation, invitationFor found)
        joinWith book secret invitation bob = do
            organization <-
                expectJust "an organization" (membershipOrganization (bookMembership (openedState book)))
            runInvitationUseCase
                book {openedActor = User (Registered bob), openedPresence = Nothing}
                secret
                (\digest _ -> Right . pure <$> makeEvidenceFor otherScalar bobKey organization digest True)
                ( \env st ->
                    joinActor env st invitation secret bob (NewCredential bobKey (publicKeyFor otherScalar) "phone")
                )
