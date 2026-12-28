{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE UndecidableInstances #-}

{- | 派生データのための、速く読める表現（設計書 9.13.5）。正本の表現（'Infrastructure.Codec.Stored'）ではない。

署名・'TxDigest'・同期・バックアップの対象にしない。書いた端末の、同じ版の OWL だけが読む。

* 形は型の構造から決まる：構成子の番号と、欄を順に並べたもの。欄の名前は書かない
* 文字列と UUID は、二度以上現れるものを辞書に一度だけ書き、本文からは番号で指す。読んだ後も一つの値を共有する
* 整数は可変長で、大きさに上限がない

型の形が変われば、同じバイト列が違う意味になる。書いたときと同じ形かは、'compactFingerprint' を認証する付加データに含めて
確かめる（呼び出し側）。読取りは、範囲・番号・余りを確かめ、合わなければ 'Nothing' を返す。
-}
module Infrastructure.Codec.Compact
    ( Compact
    , encodeCompact
    , decodeCompact
    , compactFingerprint
    )
where

import Data.Bits (shiftR)
import Data.ByteString (ByteString)
import Data.Kind (Type)
import Data.Map.Strict (Map)
import Data.Ratio (denominator, numerator, (%))
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Calendar (Day (..))
import Data.Time.Clock (UTCTime (..), diffTimeToPicoseconds, picosecondsToDiffTime)
import Data.Typeable (Proxy (..), TypeRep, Typeable, typeRep)
import Data.UUID.Types (UUID)
import Data.Word (Word32)
import Eyrie (CommitId, DigestName (..), ValueRef (..), commitId, commitIdBytes, digestName)
import GHC.Generics
import Numeric.Natural (Natural)

import Data.Aeson qualified as Aeson
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Domain.Shared.Digest (ObjectHash, sha256)
import Infrastructure.Codec.Compact.Wire


-- * 入口


encodeCompact :: Compact a => a -> ByteString
encodeCompact = encodeWriting . write


-- | 余りなく読めたときだけ値を返す。値は計算し終えている。
decodeCompact :: Compact a => ByteString -> Maybe a
decodeCompact = decodeReading readCompact


{- | 型の形の指紋：辿れるすべての型の、構成子と欄の名前・順序・型のハッシュ。型を変えると必ず変わるので、OWL の版を
上げ忘れても、前の形で書いたものを読まない。
-}
compactFingerprint :: forall a. Compact a => ObjectHash
compactFingerprint = sha256 (TE.encodeUtf8 (T.show (Map.toAscList (Map.mapKeys show (shapesFrom @a Map.empty)))))


-- * 型の形


-- | 構成子の名前と、欄の名前・型。
type Shapes = Map TypeRep [(String, [(String, String)])]


-- * 値


{- | 写せる型。基本の型のほかは、型の構造から決まる一つの instance が受け持つ（型を足しても書き足すものはない。
基本の型が足りなければコンパイルが通らない）。
-}
class Typeable a => Compact a where
    write :: a -> Writing
    readCompact :: Reading a


    -- | この型から辿れる型の形を足す。基本の型は名前だけ（表し方は形式の版で区別する）。
    shapesFrom :: Shapes -> Shapes
    shapesFrom = Map.insert (typeRep (Proxy @a)) []


instance
    {-# OVERLAPPABLE #-}
    (GCompact (Rep a), GShape (Rep a), Generic a, Typeable a)
    => Compact a
    where
    write = gWrite . from
    readCompact = to <$> gRead
    shapesFrom seen
        | Map.member this seen = seen
        | otherwise = gShapes @(Rep a) (Map.insert this (gConstructors @(Rep a)) seen)
        where
            this = typeRep (Proxy @a)


instance Compact Text where
    write = writeText
    readCompact = readText


instance Compact UUID where
    write = writeUuid
    readCompact = readUuid


instance Compact Natural where
    write = plain . natural
    readCompact = readNatural


-- | 0, -1, 1, -2, 2 … の順の番号にして書く。
instance Compact Integer where
    write n = plain (natural (fromInteger (if n >= 0 then 2 * n else -2 * n - 1)))
    readCompact =
        (\n -> if even n then toInteger (n `shiftR` 1) else -(toInteger (n `shiftR` 1) + 1)) <$> readNatural


instance Compact Int where
    write = write . toInteger
    readCompact = do
        n <- readCompact @Integer
        if n == toInteger (fromInteger n :: Int) then pure (fromInteger n) else unreadable


instance Compact Word32 where
    write = plain . natural . fromIntegral
    readCompact = readNatural >>= bounded


instance Compact Char where
    write = write . fromEnum
    readCompact = do
        n <- readCompact
        if n >= 0 && n <= fromEnum (maxBound @Char) then pure (toEnum n) else unreadable


instance Compact Day where
    write = write . toModifiedJulianDay
    readCompact = ModifiedJulianDay <$> readCompact


instance Compact UTCTime where
    write (UTCTime day time) = write day <> write (diffTimeToPicoseconds time)
    readCompact = UTCTime <$> readCompact <*> (picosecondsToDiffTime <$> readCompact)


instance Compact Rational where
    write r = write (numerator r) <> write (denominator r)
    readCompact = do
        n <- readCompact
        d <- readCompact
        if d > 0 then pure (n % d) else unreadable


instance Compact ByteString where
    write = plain . sized
    readCompact = BS.copy <$> readSized


instance Compact CommitId where
    write i = write method <> write (commitIdBytes i)
        where
            DigestName method = digestName i
    readCompact = do
        method <- DigestName <$> readCompact
        readCompact >>= fromMaybeRead . commitId method


instance Compact ValueRef where
    write (ValueRef i n) = write i <> write n
    readCompact = ValueRef <$> readCompact <*> readCompact


-- | 証拠のダイジェストの対象だけが持つ、body の JSON。
instance Compact Aeson.Value where
    write = plain . sized . LBS.toStrict . Aeson.encode
    readCompact = readSized >>= fromMaybeRead . Aeson.decodeStrict


instance {-# OVERLAPPING #-} Compact a => Compact [a] where
    write xs = plain (natural (fromIntegral (length xs))) <> foldMap write xs
    readCompact = count >>= items readCompact
    shapesFrom = shapesFrom @a . Map.insert (typeRep (Proxy @[a])) []


instance (Compact k, Compact v, Ord k) => Compact (Map k v) where
    write = write . Map.toAscList
    readCompact = do
        entries <- readCompact
        if ascending (map fst entries) then pure (Map.fromDistinctAscList entries) else unreadable
    shapesFrom = shapesFrom @v . shapesFrom @k . Map.insert (typeRep (Proxy @(Map k v))) []


instance (Compact a, Ord a) => Compact (Set a) where
    write = write . Set.toAscList
    readCompact = do
        members <- readCompact
        if ascending members then pure (Set.fromDistinctAscList members) else unreadable
    shapesFrom = shapesFrom @a . Map.insert (typeRep (Proxy @(Set a))) []


ascending :: Ord a => [a] -> Bool
ascending xs = and (zipWith (<) xs (drop 1 xs))


-- * 型の構造から決まる形


class GCompact (f :: Type -> Type) where
    gWrite :: f p -> Writing
    gRead :: Reading (f p)


instance GCompact U1 where
    gWrite _ = mempty
    gRead = pure U1


instance Compact a => GCompact (K1 i a) where
    gWrite (K1 x) = write x
    gRead = K1 <$> readCompact


instance (GCompact f, GCompact g) => GCompact (f :*: g) where
    gWrite (x :*: y) = gWrite x <> gWrite y
    gRead = (:*:) <$> gRead <*> gRead


instance GCompact f => GCompact (S1 s f) where
    gWrite (M1 x) = gWrite x
    gRead = M1 <$> gRead


instance GCompact f => GCompact (C1 c f) where
    gWrite (M1 x) = gWrite x
    gRead = M1 <$> gRead


-- | 構成子が一つの型は、番号を書かない。
instance GCompact (C1 c f) => GCompact (D1 d (C1 c f)) where
    gWrite (M1 x) = gWrite x
    gRead = M1 <$> gRead


instance (GChoice f, GChoice g) => GCompact (D1 d (f :+: g)) where
    gWrite (M1 x) = plain (natural (fromIntegral number)) <> written
        where
            (number, written) = gChosen 0 x
    gRead = M1 <$> (count >>= gChoose)


-- | 構成子の番号は、宣言の順に 0 から。
class GChoice (f :: Type -> Type) where
    gSize :: Int
    gChosen :: Int -> f p -> (Int, Writing)
    gChoose :: Int -> Reading (f p)


instance GCompact (C1 c f) => GChoice (C1 c f) where
    gSize = 1
    gChosen n x = (n, gWrite x)
    gChoose n = if n == 0 then gRead else unreadable


instance (GChoice f, GChoice g) => GChoice (f :+: g) where
    gSize = gSize @f + gSize @g
    gChosen n = \case
        L1 x -> gChosen n x
        R1 x -> gChosen (n + gSize @f) x
    gChoose n
        | n < gSize @f = L1 <$> gChoose n
        | otherwise = R1 <$> gChoose (n - gSize @f)


-- | 構成子と欄の名前・型。
class GShape (f :: Type -> Type) where
    gConstructors :: [(String, [(String, String)])]
    gConstructors = []
    gFields :: [(String, String)]
    gFields = []


    -- | 欄の型から辿れる形を足す。
    gShapes :: Shapes -> Shapes


instance GShape f => GShape (D1 d f) where
    gConstructors = gConstructors @f
    gShapes = gShapes @f


instance (GShape f, GShape g) => GShape (f :+: g) where
    gConstructors = gConstructors @f <> gConstructors @g
    gShapes = gShapes @g . gShapes @f


instance (Constructor c, GShape f) => GShape (C1 c f) where
    gConstructors = [(conName (M1 Proxy :: C1 c Proxy ()), gFields @f)]
    gShapes = gShapes @f


instance GShape U1 where
    gShapes = id


instance (GShape f, GShape g) => GShape (f :*: g) where
    gFields = gFields @f <> gFields @g
    gShapes = gShapes @g . gShapes @f


instance (Compact a, Selector s) => GShape (S1 s (K1 i a)) where
    gFields = [(selName (M1 Proxy :: S1 s Proxy ()), show (typeRep (Proxy @a)))]
    gShapes = shapesFrom @a
