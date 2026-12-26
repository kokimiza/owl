-- | 封筒を並べて、一つのファイルにまとめる（設計書 2.8）。
module Eyrie.Format.Pack
    ( renderPack
    , readPack
    , framed
    , readFramed
    )
where

import Data.ByteString (ByteString)

import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LBS

import Eyrie.Failure
import Eyrie.Format.Bytes


-- | 初めに封筒の数を書く。封筒の境目で切れても、末尾の欠けに気付くためである。
renderPack :: [ByteString] -> ByteString
renderPack = framed "eyriepak"


-- | 並んでいる封筒と、途中で読めなくなったときの理由。読めた所までは返すので、残りのコミットを救える。
readPack :: ByteString -> ([ByteString], Maybe Unreadable)
readPack = readFramed "eyriepak"


-- | 8 文字の印、版、数、長さを付けた中身の列。
framed :: ByteString -> [ByteString] -> ByteString
framed magic items =
    LBS.toStrict
        ( Builder.toLazyByteString
            ( Builder.byteString magic
                <> Builder.word8 1
                <> Builder.word32BE (fromIntegral (length items))
                <> foldMap measured items
            )
        )


readFramed :: ByteString -> ByteString -> ([ByteString], Maybe Unreadable)
readFramed magic bytes = case BS.uncons (BS.drop (BS.length magic) bytes) of
    _ | not (magic `BS.isPrefixOf` bytes) -> ([], Just (Broken NotAnEnvelope))
    Nothing -> ([], Just (Broken CutShort))
    Just (1, rest) -> maybe ([], Just (Broken CutShort)) (uncurry (taking [])) (takeCount rest)
    Just (version, _) -> ([], Just (Newer (FormatVersion version)))
    where
        taking found left rest
            | left == (0 :: Int) = (reverse found, if BS.null rest then Nothing else Just (Broken BadLength))
            | otherwise = case takeMeasured rest of
                Nothing -> (reverse found, Just (Broken CutShort))
                Just (envelope, more) -> taking (envelope : found) (left - 1) more
