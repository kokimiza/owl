{- | 復旧コードによる Owner の復旧・鍵の更新と、承認必須の方針（設計書 6.25.8・9.8.4・9.8.5）。

別の端末として、空の鍵の置き場と別の端末 ID で同じ帳簿を開く。スマートフォンの代わりは固定鍵で作る。
-}
module Infrastructure.OpenBook.RecoverySpec (spec) where

import Data.IORef (modifyIORef', newIORef, readIORef)
import Test.Hspec hiding (after)

import Domain.Actor
    ( ActorCredential
    , ActorId
    , CredentialId
    , NewCredential (..)
    , activeCredentialsAt
    , credentialId
    , findActor
    , mkCredentialId
    )
import Domain.Book (bookActors, bookMembership)
import Domain.Membership (membershipDataKeyVersion, membershipEpoch, membershipOrganization)
import Domain.Shared.Actor (declaredUser)
import Infrastructure.OpenBook hiding (ApprovalRequired)
import Support.ApprovalBook
import Support.Fixtures (assured, expectJust)
import Support.PasskeyFixture
import Support.Store (memoryKeyStore, otherPeer)


spec :: Spec
spec = describe "復旧と鍵の更新（6.25.8・9.8.4・9.8.5）" do
    it "AC-104 FR-ACT-007 AU7 すべてのパスキーを失った Owner の登録を、復旧と同じ記録で初期化し、新しいパスキーで承認できる" $
        withApprovalBook \given -> do
            keys <- memoryKeyStore
            opened <- recovering keys given >>= accepted
            recovered <-
                recoverOwnership
                    (newPhone (approvalOwner given) opened)
                    (approvalCode given)
                    (Just (reset opened given))
                    >>= accepted
            recoveredNextCode recovered `shouldNotBe` approvalCode given
            after <- openBook keys otherPeer (declaredUser "owner") (approvalRoot given) >>= accepted
            credentials <- activeOf after (approvalOwner given)
            map credentialId credentials `shouldBe` [newId]
            -- 鍵の更新は復旧と同じ記録に含まれている
            membershipDataKeyVersion (bookMembership (openedState after)) `shouldBe` 2
    it "AC-104 AU7 新しいパスキーの所有を証明できなければ、復旧も初期化も記録しない" $
        withApprovalBook \given -> do
            keys <- memoryKeyStore
            opened <- recovering keys given >>= accepted
            count <- txCount given
            let
                failing = PasskeyReset (approvalOwner given) newCredential (\_ _ -> pure (Left PasskeyCredentialInvalid))
            recoverOwnership opened (approvalCode given) (Just failing)
                >>= (`shouldBe` Left (PeerFailure (Unapproved (PresenceFailed PasskeyCredentialInvalid))))
                    . fmap (const ())
            txCount given `shouldReturn` count
    it "9.8.5 パスキーの初期化がなくても、復旧と鍵の更新を同じ記録に書き、新しい復旧コードを返す" $
        withApprovalBook \given -> do
            keys <- memoryKeyStore
            opened <- recovering keys given >>= accepted
            recovered <- recoverOwnership opened (approvalCode given) Nothing >>= accepted
            recoveredNextCode recovered `shouldNotBe` approvalCode given
            fresh <- memoryKeyStore
            _ <-
                openForRecovery
                    fresh
                    otherPeer
                    (declaredUser "owner")
                    (approvalRoot given)
                    (recoveredNextCode recovered)
                    >>= accepted
            after <- openBook keys otherPeer (declaredUser "owner") (approvalRoot given) >>= accepted
            membershipDataKeyVersion (bookMembership (openedState after)) `shouldBe` 2
    it "NFR-SEC-016 違う復旧コードでは何も変えない" $
        withApprovalBook \given -> do
            keys <- memoryKeyStore
            wrong <- newRecoveryCode
            count <- txCount given
            openForRecovery keys otherPeer (declaredUser "owner") (approvalRoot given) wrong
                >>= either (const (pure ())) (const (expectationFailure "opened with a wrong recovery code"))
            txCount given `shouldReturn` count
    it "FR-ACT-005 鍵の更新は、承認を得てから鍵を変え、記録する" $
        withApprovalBook \given -> do
            let
                book = withPresence (approvalOwner given) (approvalBook given)
            (rotated, version) <- rotateWithDistribution book (approvalCode given) >>= accepted
            version `shouldBe` 2
            membershipDataKeyVersion (bookMembership (openedState rotated)) `shouldBe` 2
            reopened <- openWith (approvalKeys given) (approvalRoot given)
            openedTips reopened `shouldBe` openedTips rotated
            -- 続けてもう一度更新できる（記録の版と鍵がずれていない）
            snd
                <$> ( rotateWithDistribution (withPresence (approvalOwner given) reopened) (approvalCode given)
                        >>= accepted
                    )
                `shouldReturn` 3
    it "AU5 NFR-SEC-016 承認を得られなければ、鍵も帳簿も変えない" $
        withApprovalBook \given -> do
            asked <- newIORef (0 :: Int)
            count <- txCount given
            let
                declining =
                    (phone (approvalOwner given)) {
                        presenceConfirm = \_ -> Left PasskeyCancelled <$ modifyIORef' asked (+ 1)
                        }
            refused <-
                rotateWithDistribution (approvalBook given) {openedPresence = Just declining} (approvalCode given)
            fmap snd (either (Left . Just) Right refused)
                `shouldBe` Left (Just (PeerFailure (Unapproved (PresenceFailed PasskeyCancelled))))
            readIORef asked `shouldReturn` 1
            txCount given `shouldReturn` count
            -- 鍵を変えていないので、次の更新は続きの版になる
            snd
                <$> ( rotateWithDistribution
                        (withPresence (approvalOwner given) (approvalBook given))
                        (approvalCode given)
                        >>= accepted
                    )
                `shouldReturn` 2
    where
        txCount given = length . openedTxHistory <$> openWith (approvalKeys given) (approvalRoot given)
        recovering keys given =
            openForRecovery keys otherPeer (declaredUser "owner") (approvalRoot given) (approvalCode given)
        newPhone owner book = book {openedPresence = Just (phoneWith otherScalar newId owner)}
        reset opened given =
            PasskeyReset (approvalOwner given) newCredential \digest _ -> do
                organization <-
                    expectJust "an organization" (membershipOrganization (bookMembership (openedState opened)))
                Right . pure <$> makeEvidenceFor otherScalar newId organization digest True


newId :: CredentialId
newId = assured (mkCredentialId "replacement")


newCredential :: NewCredential
newCredential = NewCredential newId (publicKeyFor otherScalar) "new phone"


activeOf :: OpenBook -> ActorId -> IO [ActorCredential]
activeOf book actor = do
    found <- expectJust "the owner" (bookActors state >>= findActor actor)
    pure (activeCredentialsAt (membershipEpoch (bookMembership state)) found)
    where
        state = openedState book
