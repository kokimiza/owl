{- | 承認を伴う実行（設計書 6.25.2・6.25.5、FR-ACT-004・FR-ACT-005）。

スマートフォンの代わりに固定鍵で証拠を作る。証拠の検証・保存・読み直しは本物の経路を通る。
-}
module Infrastructure.OpenBook.ApprovalSpec (spec) where

import Data.IORef (modifyIORef', newIORef, readIORef)
import Test.Hspec hiding (before)

import Data.List.NonEmpty qualified as NE

import Application.Command.Actor.Manage (addCredential, changeApprovalPolicy, registerActor)
import Application.Command.Closing.ClosePeriod (closePeriod)
import Application.Command.Error (AppError (..))
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Closing.ClosePeriod (ClosePeriodRequest (..), ClosePeriodResponse)
import Application.Port.Resolve.Input (AckRequest (..))
import Domain.Actor
    ( ActorClaim (..)
    , ActorError (..)
    , ActorId
    , ActorRole (..)
    , ApprovalPolicy (ApprovalOptional)
    , NewCredential (..)
    , mkCredentialId
    )
import Domain.Book (BookError (..), TxHeader (..), bookLedger, bookMembership, emptyCheckInputs)
import Domain.Closing (ClosingError (..))
import Domain.Membership (membershipOrganization)
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Check (checkId)
import Domain.Shared.Digest (sha256)
import Infrastructure.OpenBook hiding (ApprovalRequired)
import Support.AppFixtures (purchase)
import Support.ApprovalBook
import Support.Fixtures (assured, expectJust)
import Support.PasskeyFixture
import Support.Store (storedTxCount)

import Domain.Ledger.Journal qualified as Journal


spec :: Spec
spec = describe "承認を伴う実行（6.25.5）" $ do
    it "AC-100（スマートフォンは模擬）FR-ACT-005 AU5 承認を求める操作は、承認を得て確定し、読み直しても検証を通る" $
        withRequired \root book owner -> do
            (saved, _) <- runUseCase (withPresence owner book) closeJanuary >>= accepted
            header <- lastTx saved
            approvedBy (txActor header) `shouldBe` Just owner
            reopened <- openWith (openedKeys saved) root
            openedTips reopened `shouldBe` [txId header]

    it "AC-103 FR-ACT-005 AU5 確認の手段がなければ、承認を求める操作だけを拒否し、通常の記帳は続けられる" $
        withRequired \root book _ -> do
            before <- storedTxCount root
            runUseCase book closeJanuary >>= refusedWith (Refused (Rejected [BookActorError ApprovalMissing]))
            storedTxCount root `shouldReturn` before
            (saved, _) <- runUseCase book (\env st -> recordTransaction env st purchase) >>= accepted
            length (Journal.findPostedEntries (bookLedger (openedState saved))) `shouldBe` 1

    it "AU5 NFR-SEC-016 本人確認に失敗したら、承認なしの確定へ切り替えない" $
        withRequired \root book owner -> do
            before <- storedTxCount root
            let
                failing = Presence (Just owner) False (\_ -> pure (Left PasskeyCredentialInvalid))
            runUseCase book {openedPresence = Just failing} closeJanuary
                >>= refusedWith (Unapproved (PresenceFailed PasskeyCredentialInvalid))
            storedTxCount root `shouldReturn` before

    it "AU3 別の内容への証拠を返されても、承認として受け付けない" $
        withRequired \root book owner -> do
            before <- storedTxCount root
            let
                other request = Right <$> makeEvidence (requestOrganization request) (sha256 "another Tx") True
            runUseCase book {openedPresence = Just (Presence (Just owner) False other)} closeJanuary
                >>= refusedWith (Unapproved (PresenceFailed PasskeyCredentialInvalid))
            storedTxCount root `shouldReturn` before

    it "FR-ACT-004 E-STO-002 承認した内容は、他の記録が先に入っても、別の Tx に付け替えて確定しない" $
        withRequired \root book owner -> do
            asked <- newIORef (0 :: Int)
            let
                once =
                    Presence (Just owner) True \request ->
                        modifyIORef' asked (+ 1) >> presenceConfirm (phone owner) request
            _ <- runUseCase book (\env st -> recordTransaction env st purchase) >>= accepted
            before <- storedTxCount root
            result <-
                runUseCase book {openedPresence = Just once} (\env st -> recordTransaction env st purchase)
            case result of
                Left (NotSaved (Stale [_] [_])) -> pure ()
                other -> expectationFailure ("expected a stale write, got " <> show (const () <$> other))
            readIORef asked `shouldReturn` 1
            storedTxCount root `shouldReturn` before

    it "FR-ACT-005 通常の記帳では確認を求めない" $
        withRequired \_ book owner -> do
            asked <- newIORef (0 :: Int)
            let
                counting =
                    (phone owner) {presenceConfirm = \r -> modifyIORef' asked (+ 1) >> presenceConfirm (phone owner) r}
            _ <-
                runUseCase book {openedPresence = Just counting} (\env st -> recordTransaction env st purchase)
                    >>= accepted
            readIORef asked `shouldReturn` 0

    it "6.25.5 --approve では、主体を記録に含む通常の記帳も承認でき、記録の中の主体は承認の証拠を持たない" $
        withRequired \root book owner -> do
            let
                always = (phone owner) {presenceAlways = True}
            (saved, _) <-
                runUseCase book {openedPresence = Just always} (\env st -> recordTransaction env st purchase)
                    >>= accepted
            header <- lastTx saved
            approvedBy (txActor header) `shouldBe` Just owner
            openedState saved `shouldNotBe` openedState book
            reopened <- openWith (openedKeys saved) root
            openedState reopened `shouldBe` openedState saved

    it "FR-ACT-005 --approve の承認を得られなければ、任意の操作でも承認なしで確定しない" $
        withRequired \root book owner -> do
            before <- storedTxCount root
            let
                failing = Presence (Just owner) True (\_ -> pure (Left PasskeyCredentialInvalid))
            runUseCase book {openedPresence = Just failing} (\env st -> recordTransaction env st purchase)
                >>= refusedWith (Unapproved (PresenceFailed PasskeyCredentialInvalid))
            storedTxCount root `shouldReturn` before

    it "AU5 役割の足りない利用者には、スマートフォンでの確認を求める前に断る" $
        withRequired \root book owner -> do
            (withMember, member) <- addMember (withPresence owner book)
            before <- storedTxCount root
            asked <- newIORef (0 :: Int)
            let
                presence =
                    Presence
                        (Just member)
                        False
                        (\_ -> modifyIORef' asked (+ 1) >> pure (Left PasskeyCredentialInvalid))
            runUseCase
                withMember {openedPresence = Just presence}
                (\env st -> changeApprovalPolicy env st ApprovalOptional)
                >>= refusedWith (Refused (Rejected [BookActorError (ApproverNotPermitted member)]))
            readIORef asked `shouldReturn` 0
            storedTxCount root `shouldReturn` before

    it "AU12 足すパスキーの所有の証明を得られなければ、Owner の承認があっても書かない" $
        withRequired \root book owner -> do
            (registered, member) <-
                runUseCase (withPresence owner book) (\env st -> registerActor env st "Bob" Member)
                    >>= accepted
            before <- storedTxCount root
            let
                credential =
                    NewCredential
                        (assured (mkCredentialId "member-credential"))
                        (publicKeyFor otherScalar)
                        "tablet"
            prepareConfirmed
                registered
                (Just (phone owner, owner))
                (\_ _ -> pure (Left PasskeyCancelled))
                (\env st -> addCredential env st member credential)
                >>= either (pure . Left) (saveCommitted registered)
                >>= refusedWith (Unapproved (PresenceFailed PasskeyCancelled))
            storedTxCount root `shouldReturn` before


-- | 2027 年 1 月を、求められた警告をすべて承知して締める。
closeJanuary :: UseCase ClosePeriodResponse
closeJanuary env st = case attempt [] of
    Left (Rejected [BookClosingError (Unacknowledged checks)]) -> attempt [AckRequest (checkId c) "確認済み" | c <- checks]
    other -> other
    where
        attempt acks = closePeriod env st (ClosePeriodRequest "2027-01" acks emptyCheckInputs)


-- | 帳簿のフォルダ・承認を必須にした帳簿・その Owner。
withRequired :: (FilePath -> OpenBook -> ActorId -> IO ()) -> IO ()
withRequired act = withApprovalBook \given ->
    act (approvalRoot given) (approvalBook given) (approvalOwner given)


-- | 承認を得て、別のパスキーを持つ Member を加える。
addMember :: OpenBook -> IO (OpenBook, ActorId)
addMember book = do
    (registered, member) <- runUseCase book (\env st -> registerActor env st "Bob" Member) >>= accepted
    organization <-
        expectJust "an organization" (membershipOrganization (bookMembership (openedState registered)))
    let
        credential = NewCredential otherCredentialId (publicKeyFor otherScalar) "tablet"
        prove digest _ = Right . pure <$> makeEvidenceFor otherScalar otherCredentialId organization digest True
    owner <- expectJust "the owner's presence" (openedPresence book)
    actor <- expectJust "the owner" (presenceActor owner)
    prepareConfirmed
        registered
        (Just (owner, actor))
        prove
        (\env st -> addCredential env st member credential)
        >>= either (fail . show) (saveCommitted registered)
        >>= accepted
        >>= \(saved, _) -> pure (saved, member)
    where
        otherCredentialId = assured (mkCredentialId "member-credential")


refusedWith :: Failure -> Either Failure a -> Expectation
refusedWith expected = either (`shouldBe` expected) (const (expectationFailure "expected a refusal"))


lastHeader :: OpenBook -> Maybe TxHeader
lastHeader = fmap (fst . NE.last) . NE.nonEmpty . openedTxHistory


lastTx :: OpenBook -> IO TxHeader
lastTx = expectJust "the last Tx" . lastHeader


approvedBy :: Actor -> Maybe ActorId
approvedBy = \case
    User (Approved actor _) -> Just actor
    _ -> Nothing
