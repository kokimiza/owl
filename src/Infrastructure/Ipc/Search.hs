{- | owl と shittaka の IPC のメッセージ（@proto/owl/search/v1/search.proto@、要件定義 8.31）。

送るのは 'Query.ExploratorySearch' の射影とクエリだけ。shittaka からの値は信頼できない入力として、
型・版・長さを確かめてから型付きの値にする（FR-SRH-010）。
符号化は @proto/owl/search/v1/vectors.txt@ の例で Rust の実装と一致することを確かめる。
-}
module Infrastructure.Ipc.Search
    ( searchVersion
    , ToSearch (..)
    , FromSearch (..)
    , encodeToSearch
    , decodeFromSearch
    )
where

import Control.Monad (guard)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Word (Word32)
import GHC.Float (castWord32ToFloat)

import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as B
import Data.Text.Encoding qualified as TE
import Steady.Utf8 qualified as Utf8

import Infrastructure.Ipc.Message (tokenLength)
import Infrastructure.Ipc.Wire
import Query.ExploratorySearch


-- | プロトコルの版。
searchVersion :: Word32
searchVersion = 1


data ToSearch
    = SendDocument SearchDocument
    | SendQuery ExploreQuery
    | -- | 文書を送り終えた
      SealDocuments
    deriving stock (Eq, Show)


data FromSearch
    = -- | 版とセッショントークン
      SearchHello Word32 ByteString
    | -- | 識別子とスコア（shittaka が並べた順）
      SearchResults [(Text, Float)]
    | SearchRefused RejectReason
    | -- | 索引に加えた件数
      SearchProgress Int
    | -- | 準備ができた（索引の件数）
      SearchReady Int
    deriving stock (Eq, Show)


encodeToSearch :: ToSearch -> ByteString
encodeToSearch =
    BS.toStrict . B.toLazyByteString . \case
        SendDocument d ->
            message 1 (text 1 (documentId d) <> varint 2 (kind (documentKey d)) <> text 3 (documentText d))
        SendQuery q -> message 2 (text 1 (queryText q) <> varint 2 (fromIntegral (queryLimit q)))
        SealDocuments -> message 3 mempty
    where
        text n = bytes n . TE.encodeUtf8
        kind = \case
            EvidenceKey _ -> 1
            JournalKey _ -> 2


-- | 読めない・定義に合わないメッセージは 'Nothing'。
decodeFromSearch :: ByteString -> Maybe FromSearch
decodeFromSearch input = do
    (n, body) <- decodeFields input >>= lastOf [1 .. 5]
    fields <- case body of
        Bytes b -> decodeFields b
        _ -> Nothing
    case n of
        1 -> do
            version <- varintAt 1 fields
            token <- bytesAt 2 fields
            guard (version <= fromIntegral (maxBound :: Word32) && BS.length token == tokenLength)
            pure (SearchHello (fromIntegral version) token)
        2 -> SearchResults <$> traverse candidate [v | (1, v) <- fields]
        3 -> varintAt 1 fields >>= fmap SearchRefused . reason
        4 -> SearchProgress <$> count fields
        _ -> SearchReady <$> count fields
    where
        count fields = do
            n <- varintAt 1 fields
            guard (n <= fromIntegral (maxBound :: Word32))
            pure (fromIntegral n)
        candidate = \case
            Bytes b -> do
                fields <- decodeFields b
                key <- bytesAt 1 fields >>= either (const Nothing) Just . Utf8.decodeUtf8'
                score <- case lastOf [2] fields of
                    Nothing -> Just 0
                    Just (_, Fixed f) | BS.length f == 4 -> Just (castWord32ToFloat (littleEndian f))
                    Just _ -> Nothing
                pure (key, score)
            _ -> Nothing
        littleEndian = BS.foldr' (\byte acc -> acc * 256 + fromIntegral byte) 0
        reason = \case
            1 -> Just RejectedId
            2 -> Just RejectedText
            3 -> Just RejectedLimit
            4 -> Just RejectedDuplicate
            5 -> Just RejectedMalformed
            6 -> Just RejectedIndex
            _ -> Nothing
