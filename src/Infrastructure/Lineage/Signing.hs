{- | 主体の署名（packages/eyrie/docs/design/08-owl.md 8.7・8.11）。

端末・復旧の鍵・招待は Ed25519 で、パスキーは認証器の応答で署名する。どの公開鍵で確かめるかは、登録の操作に付いた鍵だけで決める。
-}
module Infrastructure.Lineage.Signing
    ( keySigner
    , passkeySigner
    , challengeOf
    , checkedAgainst
    )
where

import Crypto.Error (CryptoFailable (..))
import Data.ByteString (ByteString)
import Data.Text (Text)
import Eyrie

import Data.ByteArray qualified as BA
import Steady.Ed25519 qualified as Ed
import Steady.Hash qualified as Hash

import Domain.Actor.Registry (OrganizationId, PasskeyEvidence, invitationKeyBytes)
import Domain.Authority (Change (..), Subject (Passkey), subjectOf)
import Domain.Authority.Carried (Carried (..))
import Domain.Authority.Key
import Domain.Membership (memberSigningKeyBytes, organizationRootKeyBytes)
import Infrastructure.Codec.Compact (decodeCompact, encodeCompact)
import Infrastructure.Passkey.Verify (isAnswered)


-- | 端末・復旧の鍵・招待。
keySigner :: Ed.SecretKey -> Signer
keySigner key =
    Signer edwards \(SignedMessage message) -> pure (Right (BA.convert (Ed.sign key (Ed.toPublic key) message)))


-- | パスキー。渡されたチャレンジで本人を確かめ、認証器の応答を返す関数を使う。
passkeySigner :: (ByteString -> IO (Either KeyFailure PasskeyEvidence)) -> Signer
passkeySigner answer = Signer webAuthn (fmap (fmap encodeCompact) . answer . challengeOf)


edwards, webAuthn :: Text
edwards = "ed25519/1"
webAuthn = "webauthn-es256/1"


-- | 認証器に渡すチャレンジ。署名の対象のハッシュなので、ほかの記録の承認には使えない。
challengeOf :: SignedMessage -> ByteString
challengeOf (SignedMessage message) = BA.convert (Hash.hashWith Hash.SHA256 message)


{- | 登録の操作に付いた公開鍵で、署名を確かめる。

この組織の RP ID で答えたパスキーだけを認める。方式を知らなければ、偽物とも本物とも言わない。
-}
checkedAgainst :: OrganizationId -> Carried p -> SignedMessage -> Signature -> Checked
checkedAgainst org (Carried change' key) signed@(SignedMessage message) (Signature scheme' bytes)
    | scheme' `notElem` [edwards, webAuthn] = UnknownScheme
    | isRight' = Genuine
    | otherwise = Forged
    where
        isRight' = case key of
            Just (DeviceVerifier public) -> isSignedBy (memberSigningKeyBytes public)
            Just (InvitationVerifier public) -> isSignedBy (invitationKeyBytes public)
            Just (RecoveryVerifier public) -> isSignedBy (organizationRootKeyBytes public)
            Just (PasskeyVerifier public) -> case (change', decodeCompact bytes) of
                (Enrolling permissions _ _, Just evidence)
                    | scheme' == webAuthn
                    , Just (Passkey actor credential) <- subjectOf permissions ->
                        isAnswered org (challengeOf signed) actor credential public evidence
                _ -> False
            Nothing -> False
        isSignedBy public =
            scheme' == edwards && case (Ed.publicKey public, Ed.signature bytes) of
                (CryptoPassed known, CryptoPassed signature) -> Ed.verify known message signature
                _ -> False
