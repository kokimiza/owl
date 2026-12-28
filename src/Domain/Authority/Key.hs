-- | 主体を確かめる公開鍵と、記録の鍵の名前（eyrie の設計書 8.11）。
module Domain.Authority.Key
    ( VerifyingKey (..)
    , RecordKeyName
    , mkRecordKeyName
    , recordKeyNameBytes
    )
where

import Data.ByteString (ByteString)
import GHC.Generics (Generic)

import Data.ByteString qualified as BS

import Domain.Actor.Registry (InvitationKey, PasskeyPublicKey)
import Domain.Membership (MemberSigningKey, OrganizationRootKey)


-- | 主体の署名を確かめる公開鍵。種類が違えば、同じバイト列でも別の鍵とする。
data VerifyingKey
    = DeviceVerifier MemberSigningKey
    | PasskeyVerifier PasskeyPublicKey
    | InvitationVerifier InvitationKey
    | RecoveryVerifier OrganizationRootKey
    deriving stock (Eq, Generic, Ord, Show)


-- | 記録の鍵の名前。鍵の中身から決まるので、違う鍵が同じ名前になることはない。
newtype RecordKeyName = RecordKeyName ByteString
    deriving stock (Eq, Generic, Ord, Show)


recordKeyNameBytes :: RecordKeyName -> ByteString
recordKeyNameBytes (RecordKeyName raw) = raw


-- | 長さが 16 バイトでなければ作らない。
mkRecordKeyName :: ByteString -> Maybe RecordKeyName
mkRecordKeyName raw
    | BS.length raw == 16 = Just (RecordKeyName raw)
    | otherwise = Nothing
