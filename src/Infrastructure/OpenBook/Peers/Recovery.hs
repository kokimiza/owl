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
import Data.UUID.Types (UUID)

import Crypto.PubKey.Ed25519 qualified as Ed
import Data.ByteArray qualified as BA

import Application.Command.Membership.RecoverOwner (recoverOwner)
import Application.Port.Membership.RecoverOwner (RecoverOwnerRequest (..))
import Domain.Actor (ActorClaim (..), ActorId, NewCredential)
import Domain.Book (bookMembership)
import Domain.Membership
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..))
import Infrastructure.Crypto.KeyStore (KeySlot (..), readKey)
import Infrastructure.Membership
import Infrastructure.Membership.Signers (restoreTrustedSigners)
import Infrastructure.OpenBook.Actor (runProofUseCase)
import Infrastructure.OpenBook.Peers.Common
import Infrastructure.OpenBook.Peers.Rotation
import Infrastructure.OpenBook.Session
import Infrastructure.Store.Identity (loadIdentity)


-- | 復旧コードで帳簿の鍵をこの端末に戻し、正本からほかの端末の公開鍵を取り戻して、帳簿を開く（9.8.5）。正本は変えない。
openForRecovery
    :: KeyStore -> UUID -> Actor -> FilePath -> RecoveryCode -> IO (Either PeerError OpenBook)
openForRecovery keys peer actor root code = runExceptT do
    withExceptT PeerStore do
        ExceptT (recoverBookKeys keys root peer code)
        book <- ExceptT (loadIdentity root) >>= maybe (throwError (MissingIdentity root)) pure
        ExceptT (restoreTrustedSigners keys book peer root)
    withExceptT PeerStore (ExceptT (openBook keys peer actor root))


-- | 復旧に合わせて初期化する利用者のパスキー：利用者・新しいパスキー・その所有の証明を得る手順（AU7・AU12）。
data PasskeyReset = PasskeyReset ActorId NewCredential ProofCeremony


-- | 復旧の結果。復旧の記録の後で鍵の更新だけができなかったときは、その理由を持つ。
data Recovered = Recovered {
    recoveredEpoch :: Epoch
    , recoveredKeysPending :: Maybe PeerError
    }
    deriving stock (Eq, Show)


{- | Organization Root 鍵で新しい Owner として復旧する（9.8.5）。
既存の構成員はすべて失効し、鍵も更新する。パスキーの初期化は、復旧と同じ Tx でだけ行う（AU7）。

復旧と鍵の更新は別の Tx である。承認必須の方針では鍵の更新に Owner の承認が要るため、
足したパスキーは復旧の Tx の後の Epoch で初めて使える（AU12）。

分岐した帳簿では鍵の更新はできず、理由を添えて残る。失われた鍵の代わりは作ってあるので、分岐を解決してから更新する。
-}
recoverOwnership
    :: OpenBook -> RecoveryCode -> Maybe PasskeyReset -> IO (Either PeerError Recovered)
recoverOwnership session code reset = runExceptT do
    Id repository <- maybe (throwError PeerNoBook) pure (openedRepository session)
    org <- maybe (throwError PeerNoOrganization) pure (membershipOrganization (membershipOf session))
    let
        keys = openedKeys session
        peer = openedPeer session
        keyOf = maybe (throwError PeerKeyUnavailable) pure
    (signing, exchange) <- liftIO (ownPublicKeys keys repository peer) >>= keyOf
    seed <- liftIO (readKey keys repository peer RootKey) >>= keyOf . either (const Nothing) id
    secret <- keyOf (maybeCryptoError (Ed.secretKey (BA.convert seed :: ByteString)))
    let
        -- 分岐していれば、記録は一つの枝の上に書く。署名するのは、その枝の帳簿の Epoch
        signatureAt state =
            BA.convert . Ed.sign secret (Ed.toPublic secret) $
                ownerRecoveryMessage org (membershipEpoch (bookMembership state)) (Id peer) signing exchange
        recover passkey env state =
            recoverOwner env state (RecoverOwnerRequest (Id peer) signing exchange (signatureAt state) passkey)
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
            }
