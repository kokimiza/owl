{- | 招待の秘密と、参加するときの署名（設計書 6.25.8）。

招待の秘密は署名の鍵で、記録するのは公開鍵だけである。参加する側は、足すパスキーと利用者に、招待の鍵で署名する。
秘密は、参加した後も記録に現れない。署名は足すパスキーを含むので、写しても、ほかのパスキーは足せない。
-}
module Domain.Actor.Invitation
    ( InvitationSecret
    , mkInvitationSecret
    , invitationSecretBytes
    , invitationKeyOf
    , invitationSigningKey
    , signJoining
    , verifyJoining
    )
where

import Crypto.Error (CryptoFailable (..), maybeCryptoError)
import Data.ByteString (ByteString)

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.UUID.Types qualified as UUID
import Steady.Ed25519 qualified as Ed

import Domain.Actor.Registry.Entity (NewCredential (..))
import Domain.Actor.Registry.Key
import Domain.Shared.Id (Id (..))


newtype InvitationSecret = InvitationSecret Ed.SecretKey
    deriving stock Eq


instance Show InvitationSecret where show _ = "<招待の秘密>"


-- | 32 バイトの乱数から作る。
mkInvitationSecret :: ByteString -> Maybe InvitationSecret
mkInvitationSecret = fmap InvitationSecret . maybeCryptoError . Ed.secretKey


invitationSecretBytes :: InvitationSecret -> ByteString
invitationSecretBytes (InvitationSecret secret) = BA.convert secret


invitationKeyOf :: InvitationSecret -> InvitationKey
invitationKeyOf (InvitationSecret secret) = InvitationKey (BA.convert (Ed.toPublic secret))


-- | 参加の記録に連名する鍵。秘密そのものなので、画面やログに出さない。
invitationSigningKey :: InvitationSecret -> Ed.SecretKey
invitationSigningKey (InvitationSecret secret) = secret


signJoining
    :: InvitationSecret -> OrganizationId -> InvitationId -> ActorId -> NewCredential -> JoiningSignature
signJoining (InvitationSecret secret) org invitation actor new =
    JoiningSignature
        (BA.convert (Ed.sign secret (Ed.toPublic secret) (joiningMessage org invitation actor new)))


verifyJoining
    :: InvitationKey
    -> OrganizationId
    -> InvitationId
    -> ActorId
    -> NewCredential
    -> JoiningSignature
    -> Bool
verifyJoining key org invitation actor new signed =
    case (Ed.publicKey (invitationKeyBytes key), Ed.signature (joiningSignatureBytes signed)) of
        (CryptoPassed public, CryptoPassed signature) ->
            Ed.verify public (joiningMessage org invitation actor new) signature
        _ -> False


-- | 長さの決まっていない credential ID は、最後に置く。
joiningMessage :: OrganizationId -> InvitationId -> ActorId -> NewCredential -> ByteString
joiningMessage org invitation actor new =
    BS.concat
        [ "owl/actor-joining/1"
        , bytesOf org
        , bytesOf invitation
        , bytesOf actor
        , passkeyPublicKeyBytes (newCredentialKey new)
        , credentialIdBytes (newCredentialId new)
        ]
    where
        bytesOf :: Id k -> ByteString
        bytesOf (Id uuid) = LBS.toStrict (UUID.toByteString uuid)
