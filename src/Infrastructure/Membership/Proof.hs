-- | 端末の認証の署名と検証（9.10.2）。
module Infrastructure.Membership.Proof
    ( founderOf
    , ownPublicKeys
    , peerAuthMessage
    , signPeerProof
    , verifyPeerProof
    )
where

import Crypto.Error (CryptoFailable (..))
import Data.ByteArray (ScrubbedBytes)
import Data.ByteString (ByteString)
import Data.UUID.Types (UUID)

import Crypto.PubKey.Curve25519 qualified as X25519
import Crypto.PubKey.Ed25519 qualified as Ed
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LBS
import Data.UUID.Types qualified as UUID

import Domain.Book (BookId)
import Domain.Membership
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..))
import Infrastructure.Crypto.KeyStore (KeySlot (..), KeyStore, readKey)
import Query.NetworkPulse (ConnRole (..))


-- | 鍵置き場の秘密鍵から公開鍵を導く。Root 鍵を持たない端末は 'Nothing'。
founderOf :: KeyStore -> UUID -> UUID -> IO (Maybe OrganizationFounder)
founderOf keys repository peer = do
    root <- publicOf RootKey
    signing <- publicOf SigningKey
    exchange <- exchangePublic
    pure do
        r <- root >>= mkOrganizationRootKey
        s <- signing >>= mkMemberSigningKey
        e <- exchange >>= mkMemberExchangeKey
        pure (OrganizationFounder (Id peer) r s e)
    where
        publicOf slot =
            readKey keys repository peer slot >>= \case
                Right (Just seed) -> case Ed.secretKey (BA.convert seed :: ByteString) of
                    CryptoPassed secret -> pure (Just (BA.convert (Ed.toPublic secret)))
                    CryptoFailed _ -> pure Nothing
                _ -> pure Nothing
        exchangePublic =
            readKey keys repository peer ExchangeKey >>= \case
                Right (Just seed) -> case X25519.secretKey (BA.convert seed :: ByteString) of
                    CryptoPassed secret -> pure (Just (BA.convert (X25519.toPublic secret)))
                    CryptoFailed _ -> pure Nothing
                _ -> pure Nothing


-- | 自端末の署名・鍵交換の公開鍵（ペアリングで相手に渡す）。
ownPublicKeys
    :: KeyStore -> UUID -> UUID -> IO (Maybe (MemberSigningKey, MemberExchangeKey))
ownPublicKeys keys repository peer =
    founderOf keys repository peer >>= \case
        Just founder -> pure (Just (founderSigningKey founder, founderExchangeKey founder))
        Nothing -> do
            -- Root 鍵を持たない端末でも自分の公開鍵は出せる
            signing <- edPublic SigningKey
            exchange <- xPublic
            pure do
                s <- signing >>= mkMemberSigningKey
                e <- exchange >>= mkMemberExchangeKey
                pure (s, e)
    where
        edPublic slot =
            readKey keys repository peer slot >>= \case
                Right (Just seed) -> case Ed.secretKey (BA.convert seed :: ByteString) of
                    CryptoPassed secret -> pure (Just (BA.convert (Ed.toPublic secret)))
                    CryptoFailed _ -> pure Nothing
                _ -> pure Nothing
        xPublic =
            readKey keys repository peer ExchangeKey >>= \case
                Right (Just seed) -> case X25519.secretKey (BA.convert seed :: ByteString) of
                    CryptoPassed secret -> pure (Just (BA.convert (X25519.toPublic secret)))
                    CryptoFailed _ -> pure Nothing
                _ -> pure Nothing


{- | Peer 認証で署名する内容（9.10.2）。Exporter・両端末・組織・帳簿・ALPN・Epoch・
プロトコル版・役割を、長さ付きで並べる。接続ごとに Exporter が違うため使い回せない。
-}
peerAuthMessage
    :: ByteString
    -- ^ Exporter
    -> UUID
    -- ^ 署名する端末
    -> UUID
    -- ^ 相手の端末
    -> OrganizationId
    -> BookId
    -> Epoch
    -> ConnRole
    -> ByteString
peerAuthMessage exporter signer other (Id org) (Id book) (Epoch epoch) role =
    BS.concat
        [ frame "owl/peer-auth/1"
        , frame exporter
        , frame (uuid signer)
        , frame (uuid other)
        , frame (uuid org)
        , frame (uuid book)
        , frame "owl/1"
        , frame (word64 epoch)
        , frame (word32 1)
        , frame (BS.singleton (roleByte role))
        ]
    where
        frame bytes = word32 (fromIntegral (BS.length bytes)) <> bytes
        uuid = LBS.toStrict . UUID.toByteString
        word32 = LBS.toStrict . Builder.toLazyByteString . Builder.word32BE
        word64 = LBS.toStrict . Builder.toLazyByteString . Builder.word64BE . fromIntegral
        roleByte = \case Dialer -> 0; Listener -> 1


-- | 自端末の証明：版・Epoch・署名。署名鍵がなければ 'Nothing'。
signPeerProof
    :: ScrubbedBytes
    -- ^ 署名鍵の種
    -> ByteString
    -> UUID
    -> UUID
    -> OrganizationId
    -> BookId
    -> Epoch
    -> ConnRole
    -> Maybe ByteString
signPeerProof seed exporter signer other org book epoch@(Epoch n) role =
    case Ed.secretKey (BA.convert seed :: ByteString) of
        CryptoFailed _ -> Nothing
        CryptoPassed secret ->
            Just
                ( BS.concat
                    [ BS.singleton 1
                    , LBS.toStrict (Builder.toLazyByteString (Builder.word64BE (fromIntegral n)))
                    , BA.convert
                        (Ed.sign secret (Ed.toPublic secret) (peerAuthMessage exporter signer other org book epoch role))
                    ]
                )


{- | 相手の証明の検証（9.10.2）。登録済みで、その Epoch で有効な端末の署名だけを受け入れる。
未登録の端末・失効後の Epoch・組織や帳簿の不一致はすべて拒否する。

相手の Epoch が自分の知るものより新しくても、登録を知っている端末の署名なら受け入れる。構成員の変更の間
つながっていなかった端末は、これを拒否すると同期できず、変更にも追いつけない。まだ知らない失効は、相手が
失効前の Epoch を名乗れば見分けられないので、拒否しても防げない（受け取る記録は Quarantine が一つずつ確かめる）。
-}
verifyPeerProof
    :: MembershipState
    -> OrganizationId
    -> BookId
    -> UUID
    -- ^ 自端末
    -> ConnRole
    -- ^ 自端末の役割
    -> UUID
    -- ^ 相手が名乗る端末
    -> ByteString
    -- ^ Exporter
    -> ByteString
    -- ^ 証明
    -> Bool
verifyPeerProof state org book own ownRole claimed exporter proof =
    case parseProof proof of
        Nothing -> False
        Just (epoch, signature) ->
            case validAt (Id claimed) epoch state of
                Nothing -> False
                Just member -> case ( Ed.publicKey (memberSigningKeyBytes (memberSigningKey member))
                                    , Ed.signature signature
                                    ) of
                    (CryptoPassed public, CryptoPassed proof') ->
                        Ed.verify
                            public
                            (peerAuthMessage exporter claimed own org book epoch (opposite ownRole))
                            proof'
                    _ -> False
    where
        opposite = \case Dialer -> Listener; Listener -> Dialer
        parseProof bytes
            | BS.length bytes == 1 + 8 + 64
            , BS.head bytes == 1 =
                Just
                    ( Epoch (foldl' (\acc b -> acc * 256 + fromIntegral b) 0 (BS.unpack (BS.take 8 (BS.drop 1 bytes))))
                    , BS.drop 9 bytes
                    )
            | otherwise = Nothing
