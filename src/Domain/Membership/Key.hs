-- | 構成員の鍵と招待の秘密（長さを確かめた値オブジェクト。設計書 6.22）。
module Domain.Membership.Key
    ( OrganizationId
    , PeerId
    , InviteId
    , MemberSigningKey (..)
    , mkMemberSigningKey
    , memberSigningKeyBytes
    , MemberExchangeKey (..)
    , mkMemberExchangeKey
    , memberExchangeKeyBytes
    , OrganizationRootKey (..)
    , mkOrganizationRootKey
    , organizationRootKeyBytes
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

import Domain.Shared.Digest (Digest, HashPurpose (PeerInvitationPurpose), sha256)
import Domain.Shared.Id (Id (..), Kind (..))


type OrganizationId = Id 'KOrganization


type PeerId = Id 'KPeer


type InviteId = Id 'KInvitation


-- | 端末の署名公開鍵（Ed25519、32 バイト）。
newtype MemberSigningKey = MemberSigningKey ByteString
    deriving stock (Data, Eq, Generic, Ord, Show)


mkMemberSigningKey :: ByteString -> Maybe MemberSigningKey
mkMemberSigningKey raw
    | BS.length raw == 32 = Just (MemberSigningKey raw)
    | otherwise = Nothing


memberSigningKeyBytes :: MemberSigningKey -> ByteString
memberSigningKeyBytes (MemberSigningKey raw) = raw


-- | 端末の鍵交換公開鍵（X25519、32 バイト）。包装された鍵の受け取りに使う。
newtype MemberExchangeKey = MemberExchangeKey ByteString
    deriving stock (Data, Eq, Generic, Ord, Show)


mkMemberExchangeKey :: ByteString -> Maybe MemberExchangeKey
mkMemberExchangeKey raw
    | BS.length raw == 32 = Just (MemberExchangeKey raw)
    | otherwise = Nothing


memberExchangeKeyBytes :: MemberExchangeKey -> ByteString
memberExchangeKeyBytes (MemberExchangeKey raw) = raw


-- | Organization Root 公開鍵（Ed25519、32 バイト）。Owner の復旧（9.8.5）の検証に使う。
newtype OrganizationRootKey = OrganizationRootKey ByteString
    deriving stock (Data, Eq, Generic, Ord, Show)


mkOrganizationRootKey :: ByteString -> Maybe OrganizationRootKey
mkOrganizationRootKey raw
    | BS.length raw == 32 = Just (OrganizationRootKey raw)
    | otherwise = Nothing


organizationRootKeyBytes :: OrganizationRootKey -> ByteString
organizationRootKeyBytes (OrganizationRootKey raw) = raw


-- | 招待の秘密（256 ビット。9.10.3）。記録するのはハッシュだけで、秘密は Tx に残さない。
newtype InvitationSecret = InvitationSecret ByteString
    deriving stock (Data, Eq, Generic, Ord)


instance Show InvitationSecret where show _ = "<招待の秘密>"


mkInvitationSecret :: ByteString -> Maybe InvitationSecret
mkInvitationSecret raw
    | BS.length raw == 32 = Just (InvitationSecret raw)
    | otherwise = Nothing


invitationSecretBytes :: InvitationSecret -> ByteString
invitationSecretBytes (InvitationSecret raw) = raw


-- | 招待の秘密のハッシュ。前置きで他の用途のハッシュと分ける。
hashInvitationSecret :: InvitationSecret -> Digest 'PeerInvitationPurpose
hashInvitationSecret (InvitationSecret raw) = sha256 ("owl/peer-invitation/1" <> raw)
