-- | サインイン・サインアウト（設計書 6.25.3、FR-ACT-010）。スマートフォンの代わりは固定鍵のパスキー。
module Infrastructure.OpenBook.SignInSpec (spec) where

import Data.Time.Clock (addUTCTime, getCurrentTime)
import Test.Hspec

import Application.Command.Actor.Manage (changeApprovalPolicy)
import Application.Command.Error (AppError (Rejected))
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Domain.Actor
    ( ActorClaim (..)
    , ActorError (ApprovalMissing)
    , credentialId
    , credentialKey
    , maxSessionLength
    )
import Domain.Book (BookError (BookActorError), TxHeader (..))
import Domain.Shared.Actor (Actor (..))
import Infrastructure.OpenBook hiding (ApprovalRequired)
import Infrastructure.Passkey (verifyEvidenceAssertion)
import Support.AppFixtures (purchase)
import Support.ApprovalBook
import Support.PasskeyFixture (makeEvidence)
import Support.Store (storedTxCount)

import Domain.Actor qualified as Actor


spec :: Spec
spec = describe "サインイン（6.25.3）" do
    it "AC-106 FR-ACT-010 一度の確認の後、記録ごとの確認なしで、サインイン中の利用者として記帳できる" $
        withApprovalBook \given -> do
            (signedIn, local) <-
                beginSession phoneCeremony maxSessionLength (approvalBook given) (approvalOwner given) >>= accepted
            (once, _) <- runUseCase signedIn (\env st -> recordTransaction env st purchase) >>= accepted
            (twice, _) <- runUseCase once (\env st -> recordTransaction env st purchase) >>= accepted
            let
                claim = User (SignedIn (approvalOwner given) (localSessionId local))
            [txActor h | (h, _) <- openedTxHistory twice, txId h `elem` openedTips twice] `shouldBe` [claim]
            -- 開き直しても、同じセッションとして続けられる
            reopened <- openWith (approvalKeys given) (approvalRoot given)
            fst <$> currentClaim reopened Nothing Nothing `shouldReturn` claim
    it "AU11 サインインだけでは、承認を求める操作を確定しない" $
        withApprovalBook \given -> do
            (signedIn, _) <-
                beginSession phoneCeremony maxSessionLength (approvalBook given) (approvalOwner given) >>= accepted
            runUseCase signedIn (\env st -> changeApprovalPolicy env st Actor.ApprovalOptional)
                >>= (`shouldBe` Left (Refused (Rejected [BookActorError ApprovalMissing]))) . fmap (const ())
    it "FR-ACT-006 確認できなければ、何も記録せず、サインインしたことにしない" $
        withApprovalBook \given -> do
            count <- storedTxCount (approvalRoot given)
            beginSession
                (\_ _ _ -> pure (Left PasskeyCancelled))
                maxSessionLength
                (approvalBook given)
                (approvalOwner given)
                >>= (`shouldBe` Left (Unapproved (PresenceFailed PasskeyCancelled))) . fmap (const ())
            storedTxCount (approvalRoot given) `shouldReturn` count
            fst <$> currentClaim (approvalBook given) Nothing (Just (approvalOwner given))
                `shouldReturn` User (Registered (approvalOwner given))
    it "AU10 セッションの長さは、長く求めても上限を超えない" $
        withApprovalBook \given -> do
            started <- getCurrentTime
            (_, local) <-
                beginSession phoneCeremony (10 * maxSessionLength) (approvalBook given) (approvalOwner given)
                    >>= accepted
            localSessionExpiresAt local `shouldSatisfy` (<= addUTCTime (maxSessionLength + 60) started)
    it "FR-ACT-010 サインアウトせずにもう一度サインインすると、新しいセッションに置き換わる" $
        withApprovalBook \given -> do
            let
                signIn book = beginSession phoneCeremony maxSessionLength book (approvalOwner given) >>= accepted
            (once, older) <- signIn (approvalBook given)
            (twice, newer) <- signIn once
            localSessionId newer `shouldNotBe` localSessionId older
            fst <$> currentClaim twice Nothing Nothing
                `shouldReturn` User (SignedIn (approvalOwner given) (localSessionId newer))
    it "FR-ACT-010 サインアウトすると、登録した利用者（本人確認なし）に戻り、二度目は何もない" $
        withApprovalBook \given -> do
            (signedIn, _) <-
                beginSession phoneCeremony maxSessionLength (approvalBook given) (approvalOwner given) >>= accepted
            ended <- endSession signedIn >>= accepted
            case ended of
                Nothing -> expectationFailure "nothing was signed out"
                Just book -> do
                    openedActor book `shouldBe` User (Registered (approvalOwner given))
                    again <- endSession book >>= accepted
                    maybe False (const True) again `shouldBe` False
    where
        phoneCeremony organization digest candidates = case candidates of
            (actor, credential) : _ -> do
                evidence <- makeEvidence organization digest True
                pure
                    $ maybe (Left PasskeyCredentialInvalid) (Right . (actor,))
                    $ verifyEvidenceAssertion
                        organization
                        digest
                        actor
                        (credentialId credential)
                        (credentialKey credential)
                        evidence
            [] -> pure (Left PasskeyCredentialInvalid)
