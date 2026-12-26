-- | 上限を超えて捨てたコミットの一覧（設計書 5.8）。本文は残さず、名前とダイジェストと大きさだけを、暗号化して残す。
module Eyrie.Format.Discards
    ( Discards (..)
    , Discard (..)
    , noDiscards
    , sealDiscards
    , openDiscards
    )
where

import Data.ByteString (ByteString)
import Data.Map.Strict (Map)

import Data.Map.Strict qualified as Map

import Eyrie.Commit (CommitId, Principal)
import Eyrie.Digest
import Eyrie.Document hiding (Fields)
import Eyrie.Document.Canonical
import Eyrie.Failure
import Eyrie.Format.Envelope
import Eyrie.Format.Fields
import Eyrie.Name


data Discards = Discards {
    listed :: !(Map CommitId Discard)
    , unlisted :: !Int
    -- ^ 一覧がいっぱいで、名前を残さなかった数。同じものを二度数えることがある
    }
    deriving stock (Eq, Show)


data Discard = Discard {
    formerly :: !Name
    , wroteIt :: !Principal
    -- ^ 統合なら、その元になったコミットの著者
    , bodySize :: !Int
    }
    deriving stock (Eq, Show)


noDiscards :: Discards
noDiscards = Discards Map.empty 0


sealDiscards :: RecordKey -> RecordName -> Name -> Nonce -> Discards -> Maybe ByteString
sealDiscards key inRecord name nonce discards =
    sealEnvelope ForDiscards key inRecord name nonce (renderPlain written)
    where
        written =
            object
                [ ("commits", List (uncurry one <$> Map.toAscList (listed discards)))
                , ("more", count (unlisted discards))
                ]
        one i d =
            object
                [ ("author", principalDocument (wroteIt d))
                , ("digest", commitIdDocument i)
                , ("name", Written (toHex (nameBytes (formerly d))))
                , ("size", count (bodySize d))
                ]
        count = Small . Int53 . fromIntegral


openDiscards :: Methods -> RecordKey -> RecordName -> ByteString -> Either Unreadable Discards
openDiscards methods key inRecord envelope = do
    (_, content) <- openEnvelope ForDiscards key inRecord envelope
    readPlain content
        >>= record (Discards <$> (Map.fromList <$> field "commits" (aList one)) <*> field "more" aCount)
    where
        one = record do
            author' <- field "author" (aPrincipal methods)
            i <- field "digest" (aCommitId methods)
            name <- field "name" (bytesOf mkName)
            bytes <- field "size" aCount
            pure (i, Discard name author' bytes)
