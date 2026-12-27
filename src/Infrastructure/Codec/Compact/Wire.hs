{- | 派生データのための速く読める表現（設計書 9.13.5）の、バイト列の部分：可変長の整数・長さの付いたバイト列・
二度以上現れる文字列と UUID の辞書。型ごとの形は 'Infrastructure.Codec.Compact' が決める。
-}
module Infrastructure.Codec.Compact.Wire
    ( Writing
    , plain
    , writeText
    , writeUuid
    , natural
    , sized
    , encodeWriting
    , Reading
    , unreadable
    , fromMaybeRead
    , readNatural
    , bounded
    , count
    , items
    , readSized
    , readText
    , readUuid
    , decodeReading
    )
where

import Control.Monad (ap, guard)
import Data.Array (Array, bounds, inRange, listArray, (!))
import Data.Bits (shiftL, shiftR, testBit, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString.Builder (Builder)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import Data.Word (Word64)
import Numeric.Natural (Natural)

import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LBS
import Data.ByteString.Unsafe qualified as Unsafe
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID
import Steady.Utf8 qualified as Utf8


-- * 書く・読む


-- | 現れた文字列と UUID、辞書の番号を受け取って書く本文。
data Writing
    = Writing ([Text] -> [Text]) ([UUID] -> [UUID]) (Map Text Integer -> Map UUID Integer -> Builder)


instance Semigroup Writing where
    Writing t u b <> Writing t' u' b' = Writing (t . t') (u . u') (\ts us -> b ts us <> b' ts us)


instance Monoid Writing where
    mempty = Writing id id (\_ _ -> mempty)


plain :: Builder -> Writing
plain b = Writing id id (\_ _ -> b)


-- | 辞書。番号は 1 から（0 は、辞書になく直接書いてあることを示す）。
data Words = Words !(Array Int Text) !(Array Int UUID)


data Step a = Read !Int !a | Unreadable


newtype Reading a = Reading {runReading :: Words -> ByteString -> Int -> Step a}


instance Functor Reading where
    fmap f (Reading r) = Reading \ws b i -> case r ws b i of
        Read j a -> Read j (f a)
        Unreadable -> Unreadable


instance Applicative Reading where
    pure a = Reading \_ _ i -> Read i a
    (<*>) = ap


instance Monad Reading where
    Reading r >>= k = Reading \ws b i -> case r ws b i of
        Read j a -> runReading (k a) ws b j
        Unreadable -> Unreadable


unreadable :: Reading a
unreadable = Reading \_ _ _ -> Unreadable


fromMaybeRead :: Maybe a -> Reading a
fromMaybeRead = maybe unreadable pure


-- | 7 ビットずつ、下の桁から。続きがあれば最上位のビットを立てる。
natural :: Natural -> Builder
natural n
    | n < 0x80 = Builder.word8 (fromIntegral n)
    | otherwise = Builder.word8 (fromIntegral (n .&. 0x7F) .|. 0x80) <> natural (n `shiftR` 7)


readNatural :: Reading Natural
readNatural = Reading \_ bytes start ->
    let
        -- 56 ビットまでは 'Int' で足し、超えたら桁数に上限のない数で続ける
        short !i !shift !acc
            | i >= BS.length bytes = Unreadable
            | shift >= 56 = long i shift (fromIntegral acc)
            | byte < 0x80 = Read (i + 1) (fromIntegral acc')
            | otherwise = short (i + 1) (shift + 7) acc'
            where
                byte = Unsafe.unsafeIndex bytes i
                acc' = acc .|. (fromIntegral (byte .&. 0x7F) `shiftL` shift) :: Int
        long !i !shift !acc
            | i >= BS.length bytes = Unreadable
            | testBit byte 7 = long (i + 1) (shift + 7) acc'
            | otherwise = Read (i + 1) acc'
            where
                byte = Unsafe.unsafeIndex bytes i
                acc' = acc .|. (fromIntegral (byte .&. 0x7F) `shiftL` shift)
    in
        short start 0 0


-- | 件数・長さ・番号。'Int' に収まらなければ読まない。
count :: Reading Int
count = readNatural >>= bounded


bounded :: forall n. (Bounded n, Integral n) => Natural -> Reading n
bounded n
    | toInteger n <= toInteger (maxBound @n) = pure (fromIntegral n)
    | otherwise = unreadable


rawBytes :: Int -> Reading ByteString
rawBytes n = Reading \_ bytes i ->
    if n <= BS.length bytes - i then Read (i + n) (BS.take n (BS.drop i bytes)) else Unreadable


sized :: ByteString -> Builder
sized bytes = natural (fromIntegral (BS.length bytes)) <> Builder.byteString bytes


readSized :: Reading ByteString
readSized = count >>= rawBytes


-- | 写しのバイト列をつかまないように、文字列は写し取る。
textBytes :: Reading Text
textBytes = readSized >>= either (const unreadable) (pure . T.copy) . Utf8.decodeUtf8'


uuidBytes :: Reading UUID
uuidBytes = (\b -> UUID.fromWords64 (word64 (BS.take 8 b)) (word64 (BS.drop 8 b))) <$> rawBytes 16
    where
        word64 = BS.foldl' (\n b -> n `shiftL` 8 .|. fromIntegral b) (0 :: Word64)


items :: Reading a -> Int -> Reading [a]
items item = go
    where
        go 0 = pure []
        go n = do
            x <- item
            rest <- go (n - 1)
            pure (x : rest)


-- | 辞書にあれば番号、なければ 0 と値そのもの。
referTo :: Ord k => k -> Builder -> Map k Integer -> Builder
referTo key itself numbers = case Map.lookup key numbers of
    Just n -> natural (fromInteger n)
    Nothing -> natural 0 <> itself


readReference :: (Words -> Array Int a) -> Reading a -> Reading a
readReference choose itself =
    count >>= \case
        0 -> itself
        n -> Reading \ws _ i ->
            let
                known = choose ws
            in
                if inRange (bounds known) n then Read i (known ! n) else Unreadable


writeText :: Text -> Writing
writeText t = Writing (t :) id (\texts _ -> referTo t (sized (TE.encodeUtf8 t)) texts)


readText :: Reading Text
readText = readReference (\(Words texts _) -> texts) textBytes


writeUuid :: UUID -> Writing
writeUuid u = Writing id (u :) (\_ uuids -> referTo u (Builder.lazyByteString (UUID.toByteString u)) uuids)


readUuid :: Reading UUID
readUuid = readReference (\(Words _ uuids) -> uuids) uuidBytes


-- * ひとまとまりのバイト列


-- | 辞書（文字列・UUID）と本文。
encodeWriting :: Writing -> ByteString
encodeWriting (Writing textsIn uuidsIn body) =
    LBS.toStrict . Builder.toLazyByteString $
        natural (fromIntegral (length texts))
            <> foldMap (sized . TE.encodeUtf8) texts
            <> natural (fromIntegral (length uuids))
            <> foldMap (Builder.lazyByteString . UUID.toByteString) uuids
            <> body (numbered texts) (numbered uuids)
    where
        texts = repeated (textsIn [])
        uuids = repeated (uuidsIn [])
        repeated :: Ord k => [k] -> [k]
        repeated found = Map.keys (Map.filter (> (1 :: Int)) (Map.fromListWith (+) (map (,1) found)))
        -- 'repeated' は昇順で重複がない
        numbered :: [k] -> Map k Integer
        numbered entries = Map.fromDistinctAscList (zip entries [1 ..])


-- | 余りなく読めたときだけ値を返す。値は計算し終えている。
decodeReading :: Reading a -> ByteString -> Maybe a
decodeReading reading bytes = do
    (texts, afterTexts) <- complete (runReading (table textBytes) noWords bytes 0)
    (uuids, afterUuids) <- complete (runReading (table uuidBytes) noWords bytes afterTexts)
    (value, end) <- complete (runReading reading (Words texts uuids) bytes afterUuids)
    value <$ guard (end == BS.length bytes)
    where
        noWords = Words (toTable []) (toTable [])
        table :: Reading a -> Reading (Array Int a)
        table item = toTable <$> (count >>= items item)
        toTable :: [a] -> Array Int a
        toTable xs = listArray (1, length xs) xs
        complete = \case
            Read end value -> Just (value, end)
            Unreadable -> Nothing
