{- | 写しに使う、速く読める並べ方（設計書 6.2）。

記録の形式ではない。この端末だけが書いて読み、合わなければ捨てて作り直すので、ほかの実装と揃える必要はない。
読んだ値は、もとのバイト列をつかまない（NFR-EYR-014）。
-}
module Eyrie.Format.Compact
    ( Packed
    , Unpacking
    , unpacked
    , packWhole
    , unpackWhole
    , packBytes
    , unpackBytes
    , unpackSlice
    , packText
    , unpackText
    , packMany
    , unpackMany
    , packMaybe
    , unpackMaybe
    , unfit
    , orUnfit
    , packId
    , unpackId
    , packDocument
    , unpackDocument
    )
where

import Control.Monad (guard, replicateM, (<$!>))
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT (..), evalStateT, get)
import Data.Bits (shiftL, shiftR, xor, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString.Builder (Builder)
import Data.Text (Text)
import Data.Word (Word64, Word8)

import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.Map.Strict qualified as Map
import Data.Text.Encoding qualified as TE
import Steady.Utf8 qualified as Utf8

import Eyrie.Commit
import Eyrie.Document


type Packed = Builder


-- | 前から順に読む。形が合わなければ、ない。
type Unpacking = StateT ByteString Maybe


-- | 余りがあれば、読めなかったことにする。
unpacked :: Unpacking a -> ByteString -> Maybe a
unpacked act = evalStateT do
    a <- act
    rest <- get
    a <$ lift (guard (BS.null rest))


unfit :: Unpacking a
unfit = lift Nothing


-- | 読んだ値から決まる答え。なければ、読めなかったことにする。
orUnfit :: Maybe a -> Unpacking a
orUnfit = lift


-- | 小さい数ほど短い。負の数も書ける。
packWhole :: Int -> Packed
packWhole n = go (fromIntegral ((n `shiftL` 1) `xor` (n `shiftR` 63)))
    where
        go :: Word64 -> Packed
        go w
            | w < 128 = Builder.word8 (fromIntegral w)
            | otherwise = Builder.word8 (fromIntegral (w .&. 127) .|. 128) <> go (w `shiftR` 7)


unpackWhole :: Unpacking Int
unpackWhole = StateT (go 0 0)
    where
        go :: Int -> Word64 -> ByteString -> Maybe (Int, ByteString)
        go shift' !total bytes = do
            (b, rest) <- BS.uncons bytes
            guard (shift' < 64)
            let
                total' = total .|. (fromIntegral (b .&. 127) `shiftL` shift')
            if b < 128
                then
                    let
                        !n = fromIntegral (total' `shiftR` 1) `xor` negate (fromIntegral (total' .&. 1))
                    in
                        Just (n, rest)
                else go (shift' + 7) total' rest


packBytes :: ByteString -> Packed
packBytes bytes = packWhole (BS.length bytes) <> Builder.byteString bytes


unpackBytes :: Unpacking ByteString
unpackBytes = do
    !bytes <- BS.copy <$> unpackSlice
    pure bytes


-- | もとのバイト列の一部を、そのまま指す。すぐに読み終えるときだけ使う。
unpackSlice :: Unpacking ByteString
unpackSlice = do
    size <- unpackWhole
    taking size


taking :: Int -> Unpacking ByteString
taking size = StateT \bytes -> do
    guard (size >= 0 && BS.length bytes >= size)
    pure (BS.splitAt size bytes)


packText :: Text -> Packed
packText = packBytes . TE.encodeUtf8


unpackText :: Unpacking Text
unpackText = do
    bytes <- unpackSlice
    either (const unfit) (\text -> pure $! text) (Utf8.decodeUtf8' bytes)


packMany :: Foldable t => (a -> Packed) -> t a -> Packed
packMany one items = packWhole (length items) <> foldMap one items


unpackMany :: Unpacking a -> Unpacking [a]
unpackMany one = do
    size <- unpackWhole
    left <- get
    -- どれも 1 バイト以上なので、残りより多いはずがない
    lift (guard (size >= 0 && size <= BS.length left))
    replicateM size one


packMaybe :: (a -> Packed) -> Maybe a -> Packed
packMaybe one = maybe (Builder.word8 0) (\a -> Builder.word8 1 <> one a)


unpackMaybe :: Unpacking a -> Unpacking (Maybe a)
unpackMaybe one =
    tag >>= \case
        0 -> pure Nothing
        1 -> do
            !a <- one
            pure (Just a)
        _ -> unfit


tag :: Unpacking Word8
tag = StateT BS.uncons


packId :: CommitId -> Packed
packId i = packText method <> Builder.byteString (commitIdBytes i)
    where
        DigestName method = digestName i


unpackId :: Unpacking CommitId
unpackId = do
    method <- DigestName <$> unpackText
    bytes <- taking 32
    lift (commitId method bytes)


packDocument :: (r -> Packed) -> Document r -> Packed
packDocument ref = go
    where
        go = \case
            Null -> Builder.word8 0
            Flag False -> Builder.word8 1
            Flag True -> Builder.word8 2
            Small (Int53 n) -> Builder.word8 3 <> packWhole (fromIntegral n)
            Written text -> Builder.word8 4 <> packText text
            List items -> Builder.word8 5 <> packMany go items
            Fields fields -> Builder.word8 6 <> packMany (\(FieldName k, v) -> packText k <> go v) (Map.toAscList fields)
            Redactable r -> Builder.word8 7 <> ref r


unpackDocument :: Unpacking r -> Unpacking (Document r)
unpackDocument ref = go
    where
        go =
            tag >>= \case
                0 -> pure Null
                1 -> pure (Flag False)
                2 -> pure (Flag True)
                3 -> Small . Int53 . fromIntegral <$!> unpackWhole
                4 -> Written <$!> unpackText
                5 -> List <$> unpackMany go
                6 -> Fields . Map.fromDistinctAscList <$> unpackMany ((,) . FieldName <$> unpackText <*> go)
                7 -> do
                    !r <- ref
                    pure (Redactable r)
                _ -> unfit
