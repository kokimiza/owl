-- | 名前と、長さの決まった乱数（設計書 2.1、2.4）。乱数は、入出力の層が作って渡す。
module Eyrie.Name
    ( RecordName
    , recordName
    , recordNameBytes
    , Name
    , mkName
    , nameBytes
    , RootSecret
    , rootSecret
    , rootSecretBytes
    , Salt
    , mkSalt
    , saltBytes
    , Nonce
    , mkNonce
    , nonceBytes
    , mergeName
    , witnessName
    )
where

import Data.ByteString (ByteString)
import Data.ByteString.Short (ShortByteString)

import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LBS
import Data.ByteString.Short qualified as SBS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Eyrie.Commit
import Eyrie.Digest


-- | 記録（履歴一つ）の名前。
newtype RecordName = RecordName ShortByteString
    deriving newtype (Eq, Ord)


instance Show RecordName where
    show = T.unpack . toHex . recordNameBytes


recordName :: ByteString -> Maybe RecordName
recordName = sized 16 RecordName


recordNameBytes :: RecordName -> ByteString
recordNameBytes (RecordName bytes) = SBS.fromShort bytes


-- | コミットと証言の名前。平文で見えるので、中身も時刻も読み取れない値にする（FR-EYR-121）。
newtype Name = Name ShortByteString
    deriving newtype (Eq, Ord)


instance Show Name where
    show = T.unpack . toHex . nameBytes


mkName :: ByteString -> Maybe Name
mkName = sized 16 Name


nameBytes :: Name -> ByteString
nameBytes (Name bytes) = SBS.fromShort bytes


-- | 根だけが持つ乱数。記録を読める者は、みな知っている。
newtype RootSecret = RootSecret ShortByteString
    deriving newtype Eq


instance Show RootSecret where
    show _ = "RootSecret"


rootSecret :: ByteString -> Maybe RootSecret
rootSecret = sized 32 RootSecret


rootSecretBytes :: RootSecret -> ByteString
rootSecretBytes (RootSecret bytes) = SBS.fromShort bytes


newtype Salt = Salt ShortByteString
    deriving newtype Eq


instance Show Salt where
    show _ = "Salt"


mkSalt :: ByteString -> Maybe Salt
mkSalt = sized 32 Salt


saltBytes :: Salt -> ByteString
saltBytes (Salt bytes) = SBS.fromShort bytes


-- | 使い捨ての値。暗号化のたびに作り、使い回さない（FR-EYR-024）。
newtype Nonce = Nonce ShortByteString
    deriving newtype (Eq, Show)


mkNonce :: ByteString -> Maybe Nonce
mkNonce = sized 24 Nonce


nonceBytes :: Nonce -> ByteString
nonceBytes (Nonce bytes) = SBS.fromShort bytes


sized :: Int -> (ShortByteString -> a) -> ByteString -> Maybe a
sized size make bytes
    | BS.length bytes == size = Just (make (SBS.toShort bytes))
    | otherwise = Nothing


-- | 統合コミットの名前。同じ親からは、どの端末でも同じになる。親は昇順で渡す。
mergeName :: RootSecret -> [CommitId] -> Name
mergeName secret parents =
    Name
        (SBS.toShort (keyedNameFor (rootSecretBytes secret) "eyrie/merge/1" (foldMap identityParts parents)))


-- | 著者ごとに一つの、証言の名前。外からは著者が分からない。
witnessName :: RootSecret -> Principal -> Name
witnessName secret (Principal commit event) =
    Name
        ( SBS.toShort
            (keyedNameFor (rootSecretBytes secret) "eyrie/witness/1" (identityParts commit <> [eventNumber]))
        )
    where
        eventNumber = LBS.toStrict (Builder.toLazyByteString (Builder.word64BE (fromIntegral event)))


-- | 方式の名前、NUL、値。値の長さは決まっているので、並べても区切りが紛れない。
identityParts :: CommitId -> [ByteString]
identityParts commit = [TE.encodeUtf8 method, "\0", commitIdBytes commit]
    where
        DigestName method = digestName commit
