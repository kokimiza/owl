{- | 復旧の鍵（packages/eyrie/docs/design/08-owl.md 8.11、11-owl-interplay.md 11.1）。

端末には置かない。復旧コードで封をし、記録の付帯物として、同期とバックアップで運ぶ。一度使うたびに、新しい鍵と新しいコードに
替える。
-}
module Infrastructure.Lineage.RecoveryKey
    ( RecoveryKey
    , newRecoveryKey
    , recoverySecret
    , recoveryExchange
    , recoveryVerifier
    , sealedRecovery
    , recoveryRecipients
    , openedRecovery
    )
where

import Control.Monad (guard)
import Crypto.Error (maybeCryptoError)
import Crypto.Random (getRandomBytes)
import Data.ByteArray (ScrubbedBytes)
import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Eyrie

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Steady.Ed25519 qualified as Ed
import Steady.X25519 qualified as X25519

import Domain.Membership (OrganizationRootKey, mkOrganizationRootKey, organizationRootKeyBytes)
import Infrastructure.Crypto (deriveFromRecoverySeed, deriveRecoveryKey, openBytes, sealBytes)
import Infrastructure.Crypto.Recovery.Code (RecoveryCode (..))
import Infrastructure.Lineage.Envelope (pieces)


-- | 署名の鍵と、記録の鍵を受け取る鍵。どちらも、一つの種から作る。
data RecoveryKey = RecoveryKey {
    seed :: ScrubbedBytes
    , recoverySecret :: Ed.SecretKey
    , recoveryExchange :: X25519.SecretKey
    }


instance Show RecoveryKey where
    show _ = "<復旧の鍵>"


newRecoveryKey :: IO RecoveryKey
newRecoveryKey = getRandomBytes 32 >>= maybe newRecoveryKey pure . fromSeed


fromSeed :: ScrubbedBytes -> Maybe RecoveryKey
fromSeed raw =
    RecoveryKey raw
        <$> maybeCryptoError (Ed.secretKey (deriveFromRecoverySeed raw "sign"))
        <*> maybeCryptoError (X25519.secretKey (deriveFromRecoverySeed raw "exchange"))


-- | 登録に書く公開鍵。
recoveryVerifier :: RecoveryKey -> Maybe OrganizationRootKey
recoveryVerifier = mkOrganizationRootKey . BA.convert . Ed.toPublic . recoverySecret


recoveryKind :: Text
recoveryKind = "owl/recovery-key/1"


{- | 復旧コードで封をする。封筒の全体に、復旧の鍵で署名する。名乗っただけの偽物を、コードで開けようとせずに済み、記録の鍵を
包む公開鍵のすり替えにも気付ける。
-}
sealedRecovery :: RecordName -> RecoveryCode -> RecoveryKey -> IO (Either String Attachment)
sealedRecovery record (RecoveryCode code) key = do
    salt <- getRandomBytes 16
    let
        public = Ed.toPublic (recoverySecret key)
        header = BA.convert public <> BA.convert (X25519.toPublic (recoveryExchange key)) <> salt
    case deriveRecoveryKey code salt of
        Left problem -> pure (Left problem)
        Right locking -> fmap (signed public header) <$> sealBytes locking (purposeOf record header) (seed key)
    where
        signed public header (nonce, ciphertext) =
            let
                content = header <> nonce <> ciphertext
            in
                Attachment
                    recoveryKind
                    (content <> BA.convert (Ed.sign (recoverySecret key) public (purposeOf record content)))


-- | 復旧の鍵ごとの、記録の鍵を包むための公開鍵。その復旧の鍵が署名したものだけを返す。
recoveryRecipients :: RecordName -> [Attachment] -> Map OrganizationRootKey ByteString
recoveryRecipients record attached = Map.fromList [(who, exchange) | (who, exchange, _) <- mapMaybe (genuine record) attached]


-- | このコードで開くもの。封筒ごとに時間のかかる計算をするので、ほかに手がかりがあれば、先に絞る。
openedRecovery :: RecordName -> RecoveryCode -> [Attachment] -> [RecoveryKey]
openedRecovery record (RecoveryCode code) attached = mapMaybe opened (mapMaybe (genuine record) attached)
    where
        opened (who, exchange, sealed) = do
            [salt, nonce, ciphertext] <- pieces [16, 24, 48] sealed
            let
                header = organizationRootKeyBytes who <> exchange <> salt
            locking <- either (const Nothing) Just (deriveRecoveryKey code salt)
            key <-
                either (const Nothing) Just (openBytes locking nonce (purposeOf record header) ciphertext)
                    >>= fromSeed
            guard (recoveryVerifier key == Just who)
            guard (BA.convert (X25519.toPublic (recoveryExchange key)) == exchange)
            pure key


genuine :: RecordName -> Attachment -> Maybe (OrganizationRootKey, ByteString, ByteString)
genuine record one = do
    guard (kind one == recoveryKind)
    [verifier, exchange, sealed, proof'] <- pieces [32, 32, 88, 64] (payload one)
    public <- maybeCryptoError (Ed.publicKey verifier)
    signature <- maybeCryptoError (Ed.signature proof')
    guard (Ed.verify public (purposeOf record (verifier <> exchange <> sealed)) signature)
    (,exchange,sealed) <$> mkOrganizationRootKey verifier


purposeOf :: RecordName -> ByteString -> ByteString
purposeOf record content = BS.concat ["owl/recovery-key/1", recordNameBytes record, content]
