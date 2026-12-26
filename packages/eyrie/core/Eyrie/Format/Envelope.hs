-- | コミットと証言を入れる、暗号化した封筒（設計書 2.1）。
module Eyrie.Format.Envelope
    ( Purpose (..)
    , RecordKey
    , recordKey
    , readyIn
    , nameOfKey
    , DeviceKey
    , deviceKey
    , sealCopy
    , openCopy
    , Header (..)
    , sealEnvelope
    , openEnvelope
    , readHeader
    )
where

import Control.Monad (unless, when)
import Crypto.Cipher.ChaChaPoly1305 (State)
import Crypto.Error (maybeCryptoError)
import Crypto.Hash (SHA256)
import Data.ByteArray (ScrubbedBytes)
import Data.ByteString (ByteString)

import Crypto.Cipher.ChaChaPoly1305 qualified as Cipher
import Crypto.KDF.HKDF qualified as HKDF
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS

import Eyrie.Commit (KeyName, keyName, keyNameBytes)
import Eyrie.Failure
import Eyrie.Format.Padding
import Eyrie.Name


-- | 用途ごとに違う鍵を導くので、ある用途の封筒を別の用途の場所に置いても開かない。
data Purpose
    = ForCommit
    | ForWitness
    | -- | 端末の間で渡すだけで、保存しない
      ForSummary
    | -- | 捨てたコミットの一覧
      ForDiscards
    | -- | 写しの索引と本文。端末の鍵だけを使う
      ForCopyIndex
    | ForCopyBodies
    deriving stock (Bounded, Enum, Eq, Show)


-- | 記録の鍵。表示も比較もできない。
data RecordKey = RecordKey {
    material :: !ScrubbedBytes
    , ready :: !(Maybe Ready)
    }


-- | 一つの記録のために、前もって計算したもの。
data Ready = Ready {
    readyFor :: !RecordName
    , readyName :: !(Maybe KeyName)
    , readyCommits :: !ScrubbedBytes
    }


-- | 一つの記録の封筒をいくつも開く前に、一度だけ計算しておく。答えは変わらない。
readyIn :: RecordName -> RecordKey -> RecordKey
readyIn record key =
    key {
        ready =
            Just (Ready record (nameOfKey record plain) (derived (purposeName ForCommit) record plain 32))
        }
    where
        plain = key {ready = Nothing}


recordKey :: ScrubbedBytes -> Maybe RecordKey
recordKey bytes
    | BA.length bytes == 32 = Just (RecordKey bytes Nothing)
    | otherwise = Nothing


{- | この端末だけの鍵。写しだけに使う。記録の鍵とは別の型にして、取り違えられないようにする。記録の鍵で写しを作ると、その鍵を
持つほかの端末が「検証済み」と偽れる（設計書 6.2）。
-}
newtype DeviceKey = DeviceKey ScrubbedBytes


deviceKey :: ScrubbedBytes -> Maybe DeviceKey
deviceKey bytes
    | BA.length bytes == 32 = Just (DeviceKey bytes)
    | otherwise = Nothing


derived :: BA.ByteArray out => ByteString -> RecordName -> RecordKey -> Int -> out
derived info record key =
    HKDF.expand (HKDF.extract (recordNameBytes record) (material key) :: HKDF.PRK SHA256) info


-- | 鍵の中身から計算する名前（FR-EYR-023）。
nameOfKey :: RecordName -> RecordKey -> Maybe KeyName
nameOfKey record key = case ready key of
    Just known | readyFor known == record -> readyName known
    _ -> keyName (derived "eyrie/key-name/1" record key 16)


data Header = Header {
    headerRecord :: RecordName
    , headerName :: Name
    , headerKey :: KeyName
    , headerNonce :: Nonce
    }
    deriving stock (Eq, Show)


magic :: ByteString
magic = "eyrie"


headerSize, tagSize :: Int
headerSize = 80
tagSize = 16


-- | 版、暗号の方式、詰め物の方式。
versions :: ByteString
versions = BS.pack [1, 1, 1]


renderHeader :: Header -> ByteString
renderHeader header =
    BS.concat
        [ magic
        , versions
        , recordNameBytes (headerRecord header)
        , nameBytes (headerName header)
        , keyNameBytes (headerKey header)
        , nonceBytes (headerNonce header)
        ]


-- | 見出しだけを読む。どの鍵が要るかを、復号の前に知るため。認証はまだ済んでいない。
readHeader :: ByteString -> Either Unreadable Header
readHeader envelope = do
    unless (magic `BS.isPrefixOf` envelope) (Left (Broken NotAnEnvelope))
    case BS.unpack (BS.take 3 (BS.drop 5 envelope)) of
        [version, suite, padding] -> do
            when (version /= 1) (Left (Newer (FormatVersion version)))
            when (suite /= 1) (Left (Newer (CipherSuite suite)))
            when (padding /= 1) (Left (Newer (PaddingRule padding)))
        _ -> Left (Broken CutShort)
    maybe (Left (Broken CutShort)) Right do
        let
            part from size = BS.take size (BS.drop from envelope)
        Header
            <$> recordName (part 8 16)
            <*> mkName (part 24 16)
            <*> keyName (part 40 16)
            <*> mkNonce (part 56 24)


cipher :: Purpose -> RecordName -> RecordKey -> Nonce -> ByteString -> Maybe State
cipher purpose record key nonce header = maybeCryptoError do
    secret <- Cipher.key (secretFor purpose record key)
    start <- Cipher.nonce24 (nonceBytes nonce)
    pure (Cipher.finalizeAAD (Cipher.appendAAD header (Cipher.initializeX secret start)))


secretFor :: Purpose -> RecordName -> RecordKey -> ScrubbedBytes
secretFor purpose record key = case ready key of
    Just known | purpose == ForCommit && readyFor known == record -> readyCommits known
    _ -> derived (purposeName purpose) record key 32


purposeName :: Purpose -> ByteString
purposeName = \case
    ForCommit -> "eyrie/commit/1"
    ForWitness -> "eyrie/witness/1"
    ForSummary -> "eyrie/summary/1"
    ForDiscards -> "eyrie/discards/1"
    ForCopyIndex -> "eyrie/copy-index/1"
    ForCopyBodies -> "eyrie/copy-bodies/1"


sealEnvelope
    :: Purpose -> RecordKey -> RecordName -> Name -> Nonce -> ByteString -> Maybe ByteString
sealEnvelope purpose key record name nonce content = do
    named <- nameOfKey record key
    let
        header = renderHeader (Header record name named nonce)
    start <- cipher purpose record key nonce header
    let
        (encrypted, end) = Cipher.encrypt (pad content) start
    pure (header <> encrypted <> BA.convert (Cipher.finalize end))


-- | 確かめる順は、記録、鍵、認証、詰め物。認証に通るまで、中身を使わない。
openEnvelope
    :: Purpose -> RecordKey -> RecordName -> ByteString -> Either Unreadable (Name, ByteString)
openEnvelope purpose key record envelope = do
    header <- readHeader envelope
    unless (headerRecord header == record) (Left OtherRecord)
    unless (nameOfKey record key == Just (headerKey header)) (Left (WrongKey (headerKey header)))
    let
        (authenticated, sealed) = BS.splitAt headerSize envelope
        (encrypted, tag) = BS.splitAt (BS.length sealed - tagSize) sealed
    start <-
        maybe (Left NotAuthentic) Right (cipher purpose record key (headerNonce header) authenticated)
    let
        (padded, end) = Cipher.decrypt encrypted start
    unless (BA.constEq tag (Cipher.finalize end)) (Left NotAuthentic)
    maybe (Left (Broken BadPadding)) (Right . (headerName header,)) (unpad padded)


sealCopy :: Purpose -> DeviceKey -> RecordName -> Name -> Nonce -> ByteString -> Maybe ByteString
sealCopy purpose (DeviceKey key) = sealEnvelope purpose (RecordKey key Nothing)


-- | 名前の違う写しを、その場所に置いても開かない。
openCopy :: Purpose -> DeviceKey -> RecordName -> Name -> ByteString -> Maybe ByteString
openCopy purpose (DeviceKey key) record name envelope = case openEnvelope purpose (RecordKey key Nothing) record envelope of
    Right (actual, content) | actual == name -> Just content
    _ -> Nothing
