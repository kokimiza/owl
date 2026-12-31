{- | この端末が持つ鍵と、その置き場（packages/eyrie/docs/design/11-owl-interplay.md 11.1）。

記録の鍵は、鍵の中身から計算した名前で引く。番号で引くと、並行した二つの鍵の更新が、同じ番号の違う鍵になる。
-}
module Infrastructure.Lineage.KeyRing
    ( Desk (..)
    , deskRecord
    , custodyOf
    , deviceSigner
    , deviceVerifier
    , keepRecordKey
    , newRecordKey
    , newRecordKeyFor
    , heldKey
    , originalKey
    , recoveryChoice
    , keepRecoveryChoice
    , witnessCopy
    , keepWitnessCopy
    , takePairKeys
    , takeDelivered
    , takeAddressedTo
    , wrapMissing
    )
where

import Control.Monad.Except (ExceptT (..), runExceptT)
import Crypto.Error (maybeCryptoError)
import Crypto.Random (getRandomBytes)
import Data.Bifunctor (first)
import Data.ByteArray (ScrubbedBytes)
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.Foldable (toList)
import Data.Maybe (catMaybes, mapMaybe)
import Data.Set (Set)
import Data.UUID.Types (UUID)
import Eyrie

import Data.ByteArray qualified as BA
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.UUID.Types qualified as UUID
import Steady.Ed25519 qualified as Ed
import Steady.X25519 qualified as X25519

import Domain.Authority.Key (VerifyingKey (DeviceVerifier))
import Domain.Book (BookId)
import Domain.Membership (PeerId, mkMemberSigningKey)
import Domain.Shared.Id (Id (..))
import Infrastructure.Crypto (deriveDeviceKey, deriveFromRecordKey)
import Infrastructure.Crypto.KeyStore
import Infrastructure.Lineage.Envelope
import Infrastructure.Lineage.Signing


-- | 帳簿と、この端末と、鍵の置き場。
data Desk = Desk {
    deskBook :: BookId
    , deskPeer :: PeerId
    , deskStore :: KeyStore
    }


-- | 記録の名前は、帳簿の識別子そのもの（INV-016）。別の帳簿の記録は、名前が違うので開かない。
deskRecord :: Desk -> Maybe RecordName
deskRecord desk = let Id book = deskBook desk in recordName (LBS.toStrict (UUID.toByteString book))


custodyOf :: Desk -> Custody
custodyOf desk =
    Custody {
        findKey = fmap (first unreachable . fmap (>>= recordKey)) . heldKey desk
        , -- 写しの鍵は、端末の署名の鍵から作る。記録の鍵を持つほかの端末には、作れない
          findDeviceKey =
            first unreachable
                . fmap (>>= deviceKey . (`deriveDeviceKey` copyUse))
                <$> readSlot desk SigningKey
        }
    where
        unreachable _ = KeysUnreachable
        copyUse = "owl/lineage-copy/1" <> foldMap recordNameBytes (deskRecord desk)


deviceSigner :: Desk -> IO (Either KeyStoreError (Maybe Signer))
deviceSigner desk = fmap (>>= fmap keySigner . maybeCryptoError . Ed.secretKey) <$> readSlot desk SigningKey


-- | この端末の署名の公開鍵。別の記録に端末を登録するときに使う。
deviceVerifier :: Desk -> IO (Either KeyStoreError (Maybe VerifyingKey))
deviceVerifier desk = fmap (>>= verifier) <$> readSlot desk SigningKey
    where
        verifier raw = do
            secret <- maybeCryptoError (Ed.secretKey raw)
            DeviceVerifier <$> mkMemberSigningKey (BA.convert (Ed.toPublic secret))


heldKey :: Desk -> KeyName -> IO (Either KeyStoreError (Maybe ScrubbedBytes))
heldKey desk = readSlot desk . RecordKeyNamed . keyNameBytes


{- | 原本を封じる鍵。記録の鍵から導くので、記録の鍵を持つ端末はどれも同じ鍵を作れる。

鍵が替わった後に封じた原本は、新しい鍵でしか開けない。古い原本は、古い記録の鍵が残っている間だけ開ける。
-}
originalKey :: Desk -> KeyName -> IO (Either KeyStoreError (Maybe ScrubbedBytes))
originalKey desk name = fmap (fmap (`deriveFromRecordKey` "owl/original/1")) <$> heldKey desk name


-- | 置き場に入れてから、名前を返す。入れられなければ、その鍵で書いてはならない。
keepRecordKey :: Desk -> ScrubbedBytes -> IO (Either KeyStoreError KeyName)
keepRecordKey desk raw = case deskRecord desk of
    Just record -> keepRecordKeyFor record desk raw
    Nothing -> pure (Left InvalidKeySize)


-- | 別の記録（仮想帳簿）の鍵。名前は、その記録の名前で計算する。違う名前で付けると、開くときに引けない。
keepRecordKeyFor :: RecordName -> Desk -> ScrubbedBytes -> IO (Either KeyStoreError KeyName)
keepRecordKeyFor record desk raw = case recordKey raw of
    Just key | Just name <- nameOfKey record key -> (name <$) <$> keepNamed desk (name, raw)
    _ -> pure (Left InvalidKeySize)


newRecordKey :: Desk -> IO (Either KeyStoreError KeyName)
newRecordKey desk = getRandomBytes 32 >>= keepRecordKey desk


newRecordKeyFor :: RecordName -> Desk -> IO (Either KeyStoreError KeyName)
newRecordKeyFor record desk = getRandomBytes 32 >>= keepRecordKeyFor record desk


{- | 手元の封筒から、足りない鍵を取り込む。取り込んだ鍵の名前を返す。

記録に書かれた受け渡しは確かめない。関係のない鍵が増えても、書くときの鍵は、記録から選ぶ（FR-EYR-131）。
-}
takeDelivered :: Desk -> [Attachment] -> IO (Either KeyStoreError (Set KeyName))
takeDelivered desk attached = runExceptT do
    mine <- (>>= maybeCryptoError . X25519.secretKey) <$> ExceptT (readSlot desk ExchangeKey)
    maybe (pure Set.empty) (ExceptT . takeAddressedTo desk attached) mine


{- | 参加の応答はすべて自端末宛て。別の端末の封筒も混ざる同期とは異なり、
一つでも開けない場合は、手元の鍵で複製が読めても参加を断る。
-}
takePairKeys :: Desk -> [Attachment] -> IO (Either KeyStoreError Bool)
takePairKeys desk attached = runExceptT do
    mine <- (>>= maybeCryptoError . X25519.secretKey) <$> ExceptT (readSlot desk ExchangeKey)
    let
        checked = do
            record <- deskRecord desk
            private <- mine
            traverse (unwrapped record private) attached
    case checked of
        Just keys@(_ : _) -> True <$ ExceptT (keepDelivered desk (Map.fromList keys))
        _ -> pure False


-- | その秘密鍵あての封筒から取り込む。新しい端末で復旧するときは、復旧の鍵を渡す。
takeAddressedTo
    :: Desk -> [Attachment] -> X25519.SecretKey -> IO (Either KeyStoreError (Set KeyName))
takeAddressedTo desk attached private =
    keepDelivered
        desk
        ( Map.fromList
            (concat [mapMaybe (unwrapped record private) attached | Just record <- [deskRecord desk]])
        )


keepDelivered :: Desk -> Map.Map KeyName ScrubbedBytes -> IO (Either KeyStoreError (Set KeyName))
keepDelivered desk offered = runExceptT (Set.fromList . catMaybes <$> traverse taking (Map.toList offered))
    where
        taking (name, raw) =
            ExceptT (heldKey desk name) >>= \case
                Just _ -> pure Nothing
                Nothing -> Just name <$ ExceptT (keepNamed desk (name, raw))


{- | 渡すと決めた相手のうち、封筒のまだない分を包む。

書いた後に止まっても、次に開いたときに足りない分だけを作れるように、いつも「あるべき封筒」との差で決める。持っていない鍵は
包めないので、飛ばす。
-}
wrapMissing :: Desk -> [Attachment] -> Set Addressed -> IO (Either KeyStoreError [Attachment])
wrapMissing desk attached wanted = runExceptT (catMaybes <$> traverse one (toList missing))
    where
        missing = Set.difference wanted (Set.fromList (mapMaybe addressed attached))
        one to =
            ExceptT (heldKey desk (keyInside to)) >>= \case
                Just raw | Just record <- deskRecord desk -> ExceptT (Right <$> wrapped record to raw)
                _ -> pure Nothing


{- | 証言の外への控え（11-owl-interplay.md 11.10）。帳簿のフォルダと一緒に巻き戻らないよう、
OSの資格情報の保管場所に置く。
-}

-- | 復旧の使用を端末ごとに控える。登録位置ごとに一つだけ保存し、同期には含めない。
recoveryChoice :: Desk -> Principal -> IO (Either KeyStoreError (Maybe BC.ByteString))
recoveryChoice desk principal =
    fmap (fmap (fmap BA.convert)) $
        readCredential (deskStore desk) (bookOf desk) (peerOf desk) (choiceLabel principal)


keepRecoveryChoice :: Desk -> Principal -> CommitId -> IO (Either KeyStoreError ())
keepRecoveryChoice desk principal chosen =
    writeCredential
        (deskStore desk)
        (bookOf desk)
        (peerOf desk)
        (choiceLabel principal)
        (BA.convert (commitIdBytes chosen))


choiceLabel :: Principal -> String
choiceLabel principal =
    "recovery/"
        <> BC.unpack (convertToBase Base16 (commitIdBytes (enrolledIn principal)))
        <> "/"
        <> show (enrolledAt principal)


witnessCopy :: Desk -> IO (Either KeyStoreError (Maybe ScrubbedBytes))
witnessCopy desk = readCredential (deskStore desk) (bookOf desk) (peerOf desk) "witness"


keepWitnessCopy :: Desk -> ScrubbedBytes -> IO (Either KeyStoreError ())
keepWitnessCopy desk = writeCredential (deskStore desk) (bookOf desk) (peerOf desk) "witness"


keepNamed :: Desk -> (KeyName, ScrubbedBytes) -> IO (Either KeyStoreError ())
keepNamed desk (name, raw) = writeKey (deskStore desk) (bookOf desk) (peerOf desk) (RecordKeyNamed (keyNameBytes name)) raw


readSlot :: Desk -> KeySlot -> IO (Either KeyStoreError (Maybe ScrubbedBytes))
readSlot desk = readKey (deskStore desk) (bookOf desk) (peerOf desk)


bookOf, peerOf :: Desk -> UUID
bookOf desk = let Id book = deskBook desk in book
peerOf desk = let Id peer = deskPeer desk in peer
