-- | 封筒を並べて、一つのファイルにまとめる（設計書 2.8）。
module Eyrie.Format.Pack
    ( renderPack
    , readPack
    )
where

import Data.ByteString (ByteString)
import Data.List (unfoldr)

import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LBS

import Eyrie.Failure
import Eyrie.Format.Bytes


magic :: ByteString
magic = "eyriepak"


renderPack :: [ByteString] -> ByteString
renderPack envelopes =
    LBS.toStrict
        (Builder.toLazyByteString (Builder.byteString magic <> Builder.word8 1 <> foldMap measured envelopes))


-- | 並んでいる封筒と、途中で読めなくなったときの理由。読めた所までは返すので、残りのコミットを救える。
readPack :: ByteString -> ([ByteString], Maybe Unreadable)
readPack bytes = case BS.uncons (BS.drop (BS.length magic) bytes) of
    _ | not (magic `BS.isPrefixOf` bytes) -> ([], Just (Broken NotAnEnvelope))
    Nothing -> ([], Just (Broken CutShort))
    Just (1, rest) ->
        let
            steps = unfoldr next rest
        in
            (foldMap (foldMap pure) steps, if Nothing `elem` steps then Just (Broken CutShort) else Nothing)
    Just (version, _) -> ([], Just (Newer (FormatVersion version)))
    where
        next rest
            | BS.null rest = Nothing
            | otherwise =
                Just (maybe (Nothing, "") (\(envelope, more) -> (Just envelope, more)) (takeMeasured rest))
