-- | 招待コードと、招待の秘密・新しい鍵を持つことの証明。
module Infrastructure.Membership.Invite
    ( InviteCode (..)
    , encodeInviteCode
    , decodeInviteCode
    , keyFingerprint
    , pairingHmac
    , pairingMessage
    , signPairPossession
    , verifyPairPossession
    , possessionMessage
    )
where

import Control.Monad (guard)
import Crypto.Error (CryptoFailable (..))
import Data.ByteArray (ScrubbedBytes)
import Data.ByteArray.Encoding (Base (Base16), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)

import Crypto.Hash qualified as Hash
import Crypto.MAC.HMAC qualified as HMAC
import Crypto.PubKey.Ed25519 qualified as Ed
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID

import Domain.Book (BookId)
import Domain.Membership
import Domain.Shared.Id (Id (..))


-- | 招待コード（9.10.3）：組織・帳簿・招待・秘密・期限・招待した端末のアドレス。
data InviteCode = InviteCode {
    codeOrganization :: OrganizationId
    , codeBook :: BookId
    , codeInvite :: InviteId
    , codeSecret :: InvitationSecret
    , codeExpiresAt :: UTCTime
    , codeAddress :: Text
    }
    deriving stock (Eq, Show)


encodeInviteCode :: InviteCode -> Text
encodeInviteCode code =
    T.intercalate
        "."
        [ "owl-peer-invite/1"
        , UUID.toText (unId (codeOrganization code))
        , UUID.toText (unId (codeBook code))
        , UUID.toText (unId (codeInvite code))
        , hex (invitationSecretBytes (codeSecret code))
        , T.show (floor (utcTimeToPOSIXSeconds (codeExpiresAt code)) :: Integer)
        , codeAddress code
        ]
    where
        unId (Id u) = u
        hex = TE.decodeUtf8 . convertToBase Base16


decodeInviteCode :: Text -> Maybe InviteCode
decodeInviteCode text = case T.splitOn "." text of
    ("owl-peer-invite/1" : org : book : invite : secret : expiry : rest)
        | not (null rest) -> do
            org' <- Id <$> UUID.fromText org
            book' <- Id <$> UUID.fromText book
            invite' <- Id <$> UUID.fromText invite
            secret' <- either (const Nothing) mkInvitationSecret (convertFromBase Base16 (TE.encodeUtf8 secret))
            expiry' <- readInteger expiry
            guard (expiry' > 0)
            pure
                ( InviteCode
                    org'
                    book'
                    invite'
                    secret'
                    (posixSecondsToUTCTime (fromIntegral expiry'))
                    (T.intercalate "." rest)
                )
    _ -> Nothing
    where
        readInteger :: Text -> Maybe Integer
        readInteger t = case reads (T.unpack t) of
            [(n, "")] -> Just n
            _ -> Nothing


-- | 公開鍵の指紋（ペアリングの承認で両端末に同じものを表示する。9.10.3）。
keyFingerprint :: MemberSigningKey -> MemberExchangeKey -> Text
keyFingerprint signing exchange =
    T.intercalate
        "-"
        [T.take 4 (T.drop (4 * i) digest) | i <- [0 .. 3]]
    where
        digest =
            TE.decodeUtf8
                ( convertToBase
                    Base16
                    ( BA.convert
                        ( Hash.hashWith
                            Hash.SHA256
                            ("owl/peer-fingerprint/1" <> memberSigningKeyBytes signing <> memberExchangeKeyBytes exchange)
                        )
                        :: ByteString
                    )
                )


-- | ペアリングの招待の秘密による認証値（9.10.3）。秘密そのものは送らない。
pairingHmac
    :: InvitationSecret
    -> ByteString
    -- ^ Exporter
    -> InviteId
    -> MemberSigningKey
    -> MemberExchangeKey
    -> ByteString
pairingHmac secret exporter invite signing exchange =
    BA.convert
        ( HMAC.hmac
            (invitationSecretBytes secret)
            (pairingMessage "owl/pair/1" exporter invite signing exchange)
            :: HMAC.HMAC Hash.SHA256
        )


-- | ペアリングの要求で認証する値：用途の名前 ‖ Exporter の値 ‖ 招待 ID ‖ 新しい端末の公開鍵（署名用・鍵交換用）。
pairingMessage
    :: ByteString -> ByteString -> InviteId -> MemberSigningKey -> MemberExchangeKey -> ByteString
pairingMessage purpose exporter (Id invite) signing exchange =
    BS.concat
        [ purpose
        , exporter
        , LBS.toStrict (UUID.toByteString invite)
        , memberSigningKeyBytes signing
        , memberExchangeKeyBytes exchange
        ]


{- | 新しい端末が、名乗った署名公開鍵の秘密鍵を持つことの証明（9.10.3）。HMAC は招待コードを知ることしか
示さないので、署名鍵そのもので同じ値に署名する。署名鍵がなければ 'Nothing'。
-}
signPairPossession
    :: ScrubbedBytes -> ByteString -> InviteId -> MemberSigningKey -> MemberExchangeKey -> Maybe ByteString
signPairPossession seed exporter invite signing exchange =
    case Ed.secretKey (BA.convert seed :: ByteString) of
        CryptoFailed _ -> Nothing
        CryptoPassed secret ->
            Just
                ( BA.convert
                    (Ed.sign secret (Ed.toPublic secret) (possessionMessage exporter invite signing exchange))
                )


verifyPairPossession
    :: ByteString -> InviteId -> MemberSigningKey -> MemberExchangeKey -> ByteString -> Bool
verifyPairPossession exporter invite signing exchange proof =
    case (Ed.publicKey (memberSigningKeyBytes signing), Ed.signature proof) of
        (CryptoPassed public, CryptoPassed signature) ->
            Ed.verify public (possessionMessage exporter invite signing exchange) signature
        _ -> False


possessionMessage :: ByteString -> InviteId -> MemberSigningKey -> MemberExchangeKey -> ByteString
possessionMessage = pairingMessage "owl/pair-possession/1"
