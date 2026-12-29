-- | 復旧コードによる Owner の復旧（9.8.5）。
module Infrastructure.OpenBook.Peers.Recovery
    ( openForRecovery
    , PasskeyReset (..)
    , Recovered (..)
    , recoverOwnership
    )
where

import Control.Monad.Except (ExceptT (..), runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Crypto.Error (maybeCryptoError)
import Data.ByteString (ByteString)
import Data.Foldable (toList)
import Data.Maybe (isJust)
import Data.UUID.Types (UUID)
import Eyrie (Attachments (..), attachedTo, localStore)
import System.Directory (doesDirectoryExist)

import Data.ByteArray qualified as BA
import Steady.Ed25519 qualified as Ed

import Application.Command.Membership.RecoverOwner (recoverOwner)
import Application.Port.Membership.RecoverOwner (RecoverOwnerRequest (..))
import Domain.Actor (ActorClaim (..), ActorId, NewCredential)
import Domain.Book (bookMembership)
import Domain.Membership
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..))
import Infrastructure.Crypto.KeyStore (KeySlot (..), readKey)
import Infrastructure.Lineage.KeyRing (takeAddressedTo)
import Infrastructure.Lineage.Recording (recoveryKeyFor)
import Infrastructure.Lineage.RecoveryKey (recoveryExchange, recoverySecret, recoveryVerifier)
import Infrastructure.Lineage.Trouble (Trouble (..))
import Infrastructure.Membership
import Infrastructure.Membership.Signers (restoreTrustedSigners)
import Infrastructure.OpenBook.Actor (runProofUseCase, runRecoveryUseCase)
import Infrastructure.OpenBook.Peers.Common
import Infrastructure.OpenBook.Peers.Rotation
import Infrastructure.OpenBook.Session
import Infrastructure.OpenBook.Session.Lineage (deskFor, recordFolder, storeErrorOf)
import Infrastructure.Passkey.Failure (PasskeyFailure (..))
import Infrastructure.Store.Identity (loadIdentity)


{- | 復旧コードで帳簿を開く（9.8.5）。正本は変えない。

記録のある帳簿では、この端末の鍵がなければ作り、復旧の鍵あての封筒から記録の鍵を
取り込んでから開く。違うコードでは何も取り込まない。コードも鍵も画面やログに出さない。
-}
openForRecovery
    :: KeyStore -> UUID -> Actor -> FilePath -> RecoveryCode -> IO (Either PeerError OpenBook)
openForRecovery keys peer actor root code = do
    present <- doesDirectoryExist (recordFolder root)
    if present
        then runExceptT do
            book <-
                withExceptT PeerStore (ExceptT (loadIdentity root))
                    >>= maybe (throwError (PeerStore (MissingIdentity root))) pure
            let
                Id repository = book
                desk = deskFor keys peer book
                at = localStore (recordFolder root)
            _ <-
                liftIO (ensurePeerKeys keys repository peer)
                    >>= either (const (throwError PeerKeyUnavailable)) pure
            recovery <-
                liftIO (recoveryKeyFor desk at code) >>= \case
                    Left trouble -> throwError (PeerStore (storeErrorOf root trouble))
                    Right Nothing -> throwError PeerRecoveryCodeMismatch
                    Right (Just key) -> pure key
            attached <-
                liftIO (attachedTo at) >>= \case
                    Left failure -> throwError (PeerStore (storeErrorOf root (NotAttached failure)))
                    Right ones -> pure (toList (attachedOnes ones))
            _ <-
                liftIO (takeAddressedTo desk attached (recoveryExchange recovery))
                    >>= either (const (throwError PeerKeyUnavailable)) pure
            withExceptT PeerStore (ExceptT (openBook keys peer actor root))
        else runExceptT do
            withExceptT PeerStore do
                ExceptT (recoverBookKeys keys root peer code)
                book <- ExceptT (loadIdentity root) >>= maybe (throwError (MissingIdentity root)) pure
                ExceptT (restoreTrustedSigners keys book peer root)
            withExceptT PeerStore (ExceptT (openBook keys peer actor root))


-- | 復旧に合わせて初期化する利用者のパスキー：利用者・新しいパスキー・その所有の証明を得る手順（AU7・AU12）。
data PasskeyReset = PasskeyReset ActorId NewCredential ProofCeremony


{- | 復旧の結果。

記録のある帳簿では、復旧・パスキーの初期化・鍵の更新を一つの記録に書き、新しい復旧
コードを返す。呼び出し側は保存の後にそれを利用者に控え直させる。記録のない帳簿では
鍵の更新だけができなかった理由を持つことがある。
-}
data Recovered = Recovered {
    recoveredEpoch :: Epoch
    , recoveredKeysPending :: Maybe PeerError
    , recoveredNextCode :: Maybe RecoveryCode
    }
    deriving stock (Eq, Show)


{- | 新しい Owner として復旧する（9.8.5）。

既存の構成員はすべて失効し、鍵も更新する。パスキーの初期化は、復旧と同じ記録でだけ
行う（AU7）。記録のある帳簿では復旧の鍵で署名し、その鍵は使い終えるので、新しい
復旧コードを返す。
-}
recoverOwnership
    :: OpenBook -> RecoveryCode -> Maybe PasskeyReset -> IO (Either PeerError Recovered)
recoverOwnership session code reset
    | isJust (openedLineage session) = recoverInLineage session code reset
    | otherwise = recoverStored session code reset


recoverInLineage
    :: OpenBook -> RecoveryCode -> Maybe PasskeyReset -> IO (Either PeerError Recovered)
recoverInLineage session code reset = runExceptT do
    book <- maybe (throwError PeerNoBook) pure (openedRepository session)
    org <- maybe (throwError PeerNoOrganization) pure (membershipOrganization (membershipOf session))
    let
        Id repository = book
        keys = openedKeys session
        peer = openedPeer session
        desk = deskFor keys peer book
        at = localStore (recordFolder (openedRoot session))
    (signing, exchange) <-
        liftIO (ensurePeerKeys keys repository peer)
            >>= either (const (throwError PeerKeyUnavailable)) pure
    recovery <-
        liftIO (recoveryKeyFor desk at code) >>= \case
            Left trouble -> throwError (PeerStore (storeErrorOf (openedRoot session) trouble))
            Right Nothing -> throwError PeerRecoveryCodeMismatch
            Right (Just key) -> pure key
    root <- maybe (throwError PeerKeyUnavailable) pure (recoveryVerifier recovery)
    let
        secret = recoverySecret recovery
        signatureAt state =
            BA.convert . Ed.sign secret (Ed.toPublic secret) $
                ownerRecoveryMessage org (membershipEpoch (bookMembership state)) (Id peer) signing exchange
        recover resetPasskey env state =
            recoverOwner
                env
                state
                (RecoverOwnerRequest (Id peer) signing exchange root (signatureAt state) resetPasskey)
        (actor', passkey, ceremony) = case reset of
            Nothing -> (openedActor session, Nothing, noProof)
            Just (PasskeyReset actor new prove) ->
                (User (Registered actor), Just (actor, new), prove)
    (saved, nextCode, _) <-
        withExceptT PeerFailure . ExceptT $
            runRecoveryUseCase
                session {openedActor = actor', openedPresence = Nothing}
                code
                ceremony
                (recover passkey)
    pure
        Recovered {
            recoveredEpoch = membershipEpoch (membershipOf saved)
            , recoveredKeysPending = Nothing
            , recoveredNextCode = Just nextCode
            }
    where
        noProof _ _ = pure (Left PasskeyCredentialInvalid)


recoverStored
    :: OpenBook -> RecoveryCode -> Maybe PasskeyReset -> IO (Either PeerError Recovered)
recoverStored session code reset = runExceptT do
    Id repository <- maybe (throwError PeerNoBook) pure (openedRepository session)
    org <- maybe (throwError PeerNoOrganization) pure (membershipOrganization (membershipOf session))
    let
        keys = openedKeys session
        peer = openedPeer session
        keyOf = maybe (throwError PeerKeyUnavailable) pure
    (signing, exchange) <- liftIO (ownPublicKeys keys repository peer) >>= keyOf
    seed <- liftIO (readKey keys repository peer RootKey) >>= keyOf . either (const Nothing) id
    secret <- keyOf (maybeCryptoError (Ed.secretKey (BA.convert seed :: ByteString)))
    root <- keyOf (mkOrganizationRootKey (BA.convert (Ed.toPublic secret)))
    let
        signatureAt state =
            BA.convert . Ed.sign secret (Ed.toPublic secret) $
                ownerRecoveryMessage org (membershipEpoch (bookMembership state)) (Id peer) signing exchange
        recover passkey env state =
            recoverOwner
                env
                state
                (RecoverOwnerRequest (Id peer) signing exchange root (signatureAt state) passkey)
    (saved, _) <- withExceptT PeerFailure . ExceptT $ case reset of
        Nothing -> runUseCase session {openedPresence = Nothing} (recover Nothing)
        Just (PasskeyReset actor new ceremony) ->
            runProofUseCase
                session {openedActor = User (Registered actor)}
                ceremony
                (recover (Just (actor, new)))
    rotated <- liftIO $ runExceptT do
        replaceLostKeys saved code
        ExceptT (rotateWithDistribution saved {openedPresence = openedPresence session} code)
    pure
        Recovered {
            recoveredEpoch = membershipEpoch (membershipOf saved)
            , recoveredKeysPending = either Just (const Nothing) rotated
            , recoveredNextCode = Nothing
            }
