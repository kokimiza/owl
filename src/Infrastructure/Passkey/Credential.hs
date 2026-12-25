-- | 登録したパスキーと hasskey の値の変換（設計書 6.25.10）。
module Infrastructure.Passkey.Credential
    ( organizationRPId
    , digestChallenge
    , storedCredentialFor
    , newCredentialFrom
    )
where

import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import Hasskey
    ( RPId
    , RealmError
    , StoredCredential (..)
    , es256KeyBytes
    , es256KeyFromBytes
    , mkLocalRealm
    , realmRPId
    )

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID

import Domain.Actor.Registry
    ( ActorCredential
    , ActorId
    , NewCredential (..)
    , OrganizationId
    , credentialId
    , credentialIdBytes
    , credentialKey
    , mkCredentialId
    , mkPasskeyPublicKey
    , passkeyPublicKeyBytes
    )
import Domain.Shared.Digest (Digest, digestHex)
import Domain.Shared.Id (Id (..))
import Domain.Shared.Text (isBlank)


-- | @owl.\<組織 ID\>.hasskey.invalid@
organizationRPId :: UUID -> Either RealmError RPId
organizationRPId = fmap realmRPId . mkLocalRealm "owl" . UUID.toText


-- | ダイジェストの生の 32 バイト（hasskey のチャレンジ）。
digestChallenge :: Digest p -> ByteString
digestChallenge = hexDecode . TE.encodeUtf8 . digestHex
    where
        hexDecode bytes = BS.pack (go (BS.unpack bytes))
            where
                go (a : b : rest) = value a * 16 + value b : go rest
                go _ = []
                value c
                    | 48 <= c && c <= 57 = c - 48
                    | 97 <= c && c <= 102 = c - 87
                    | otherwise = c - 55


-- | 登録簿のパスキーを hasskey の形にする。ユーザーハンドルは Actor ID のバイト列。
storedCredentialFor
    :: OrganizationId -> ActorId -> ActorCredential -> Maybe StoredCredential
storedCredentialFor org actor credential = do
    rpId <- either (const Nothing) Just (organizationRPId (uuidOf org))
    key <- es256KeyFromBytes (BS.drop 1 (passkeyPublicKeyBytes (credentialKey credential)))
    pure
        StoredCredential {
            storedRPId = rpId
            , storedCredentialId = credentialIdBytes (credentialId credential)
            , storedKey = key
            , storedUserId = Just (uuidBytes actor)
            }
    where
        uuidOf (Id uuid) = uuid
        uuidBytes (Id uuid) = LBS.toStrict (UUID.toByteString uuid)


-- | 登録の結果を、記録する新しいパスキーにする。所有の証明は別に要る（AU12）。
newCredentialFrom :: Text -> StoredCredential -> Maybe NewCredential
newCredentialFrom label stored = do
    credential <- mkCredentialId (storedCredentialId stored)
    key <- mkPasskeyPublicKey (BS.cons 0x04 (es256KeyBytes (storedKey stored)))
    if isBlank label
        then Nothing
        else Just (NewCredential credential key (T.strip label))
