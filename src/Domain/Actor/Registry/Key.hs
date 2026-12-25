-- | 利用者・パスキー・招待の識別と秘密（長さを確かめた値オブジェクト。設計書 6.25）。
module Domain.Actor.Registry.Key
    ( OrganizationId
    , PeerId
    , ActorId
    , SessionId
    , InvitationId
    , BookId
    , CredentialId (..)
    , mkCredentialId
    , credentialIdBytes
    , PasskeyPublicKey (..)
    , mkPasskeyPublicKey
    , passkeyPublicKeyBytes
    , PasskeyEvidence (..)
    , InvitationSecret (..)
    , mkInvitationSecret
    , invitationSecretBytes
    , hashInvitationSecret
    )
where

import Data.ByteString (ByteString)
import Data.Data (Data)
import GHC.Generics (Generic)

import Data.ByteString qualified as BS

import Domain.Shared.Digest (Digest, HashPurpose (..), sha256)
import Domain.Shared.Id (Id, Kind (..))


type OrganizationId = Id 'KOrganization


type PeerId = Id 'KPeer


type ActorId = Id 'KActor


type SessionId = Id 'KSession


type InvitationId = Id 'KInvitation


type BookId = Id 'KBook


-- | 認証器が返した credential ID（不透明なバイト列。1〜1023 バイト、WebAuthn の上限）。
newtype CredentialId = CredentialId ByteString
    deriving stock (Data, Eq, Generic, Ord, Show)


mkCredentialId :: ByteString -> Maybe CredentialId
mkCredentialId raw
    | not (BS.null raw) && BS.length raw <= 1023 = Just (CredentialId raw)
    | otherwise = Nothing


credentialIdBytes :: CredentialId -> ByteString
credentialIdBytes (CredentialId b) = b


-- | P-256 の公開鍵（非圧縮の SEC1：0x04 ‖ X ‖ Y の 65 バイト）。曲線上の点かどうかは基盤が検証する。
newtype PasskeyPublicKey = PasskeyPublicKey ByteString
    deriving stock (Data, Eq, Generic, Ord, Show)


mkPasskeyPublicKey :: ByteString -> Maybe PasskeyPublicKey
mkPasskeyPublicKey raw = case BS.uncons raw of
    Just (0x04, _) | BS.length raw == 65 -> Just (PasskeyPublicKey raw)
    _ -> Nothing


passkeyPublicKeyBytes :: PasskeyPublicKey -> ByteString
passkeyPublicKeyBytes (PasskeyPublicKey b) = b


-- | 記録に残すパスキーの署名の証拠（生のバイト列）。ドメインは解釈せず、他の端末での検証のために持つ。
data PasskeyEvidence = PasskeyEvidence {
    evidenceCredential :: CredentialId
    , evidenceAuthenticatorData :: ByteString
    , evidenceClientData :: ByteString
    , evidenceSignature :: ByteString
    }
    deriving stock (Data, Eq, Generic, Ord, Show)


-- | 招待の秘密（16 バイト以上）。記録するのはハッシュだけで、参加の Tx で初めて秘密を明かす。
newtype InvitationSecret = InvitationSecret ByteString
    deriving stock (Data, Eq, Generic, Show)


mkInvitationSecret :: ByteString -> Maybe InvitationSecret
mkInvitationSecret raw
    | BS.length raw >= 16 = Just (InvitationSecret raw)
    | otherwise = Nothing


invitationSecretBytes :: InvitationSecret -> ByteString
invitationSecretBytes (InvitationSecret b) = b


-- | 招待の秘密のハッシュ。前置きで他の用途のハッシュと分ける。
hashInvitationSecret :: InvitationSecret -> Digest 'InvitationPurpose
hashInvitationSecret (InvitationSecret b) = sha256 ("owl/actor-invitation/1" <> b)
