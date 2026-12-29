{- | 承認を必須にした帳簿と、スマートフォンの代わり（固定鍵のパスキー）。
証拠の検証・保存・読み直しは本物の経路を通る。
-}
module Support.ApprovalBook
    ( ApprovalBook (..)
    , withApprovalBook
    , phone
    , phoneWith
    , withPresence
    , openWith
    , accepted
    )
where

import Application.Command.Actor.Manage (addCredential, changeApprovalPolicy, registerActor)
import Application.Command.Book.CreateBook (createBook)
import Domain.Actor
    ( ActorClaim (..)
    , ActorId
    , ActorRole (..)
    , ApprovalPolicy (..)
    , CredentialId
    , NewCredential (..)
    )
import Domain.Book (bookMembership)
import Domain.Membership (membershipOrganization)
import Domain.Shared.Actor (Actor (..), declaredUser)
import Infrastructure.OpenBook hiding (ApprovalRequired)
import Support.AppFixtures (createRequest)
import Support.Fixtures (expectJust)
import Support.PasskeyFixture
import Support.Store (memoryKeyStore, testPeer)
import Support.TempDir (withTempDir)


-- | 固定鍵のパスキーで確認する、スマートフォンの代わり。
phone :: ActorId -> Presence
phone owner =
    Presence (Just owner) False \request ->
        Right <$> makeEvidence (requestOrganization request) (requestDigest request) True


withPresence :: ActorId -> OpenBook -> OpenBook
withPresence owner book = book {openedPresence = Just (phone owner)}


-- | 'phone' と違う鍵で確認する。
phoneWith :: Integer -> CredentialId -> ActorId -> Presence
phoneWith scalar credential owner =
    Presence (Just owner) False \request ->
        Right
            <$> makeEvidenceFor scalar credential (requestOrganization request) (requestDigest request) True


data ApprovalBook = ApprovalBook {
    approvalRoot :: FilePath
    , approvalKeys :: KeyStore
    , approvalCode :: RecoveryCode
    , approvalOwner :: ActorId
    , approvalBook :: OpenBook
    }


-- | 固定鍵のパスキーを持つ Owner がいて、承認を必須にした帳簿。
withApprovalBook :: (ApprovalBook -> IO ()) -> IO ()
withApprovalBook run = withTempDir \root -> do
    keys <- memoryKeyStore
    blank <- openWith keys root
    code <- newRecoveryCode
    empty <- prepareBook blank code >>= accepted
    (created, _) <- runUseCase empty (\env st -> createBook env st createRequest) >>= accepted
    organized <- ensureOrganization created >>= accepted
    -- 登録には Owner のパスキーの承認か復旧コードが要る。まだパスキーがないので、復旧コードで登録する
    (registered, code', owner) <-
        runRecoveryUseCase organized code noProof (\env st -> registerActor env st "Alice" Owner)
            >>= accepted
    organization <-
        expectJust "an organization" (membershipOrganization (bookMembership (openedState registered)))
    let
        prove digest _ = Right . pure <$> makeEvidence organization digest True
    (credentialed, code'', _) <-
        runRecoveryUseCase
            registered {openedActor = User (Registered owner)}
            code'
            prove
            (\env st -> addCredential env st owner (NewCredential testCredentialId testPublicKey "phone"))
            >>= accepted
    (required, _) <-
        runUseCase credentialed (\env st -> changeApprovalPolicy env st ApprovalRequired) >>= accepted
    run (ApprovalBook root keys code'' owner required)
    where
        noProof _ _ = pure (Left PasskeyCredentialInvalid)


openWith :: KeyStore -> FilePath -> IO OpenBook
openWith keys root = openBook keys testPeer (declaredUser "owner") root >>= accepted


accepted :: Show e => Either e a -> IO a
accepted = either (fail . ("expected success, got " <>) . show) pure
