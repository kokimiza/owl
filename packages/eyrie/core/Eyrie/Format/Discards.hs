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
import Data.Set (Set)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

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
    , testified :: !(Set CommitId)
    -- ^ 捨てたもののうち、自分の証言が指すもの。捨てたことと巻き戻しを見分けるために、一覧の上限とは別に残す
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
noDiscards = Discards Map.empty 0 Set.empty


sealDiscards :: RecordKey -> RecordName -> Name -> Nonce -> Discards -> Maybe ByteString
sealDiscards key inRecord name nonce discards =
    sealEnvelope ForDiscards key inRecord name nonce (renderPlain written)
    where
        written =
            object
                [ ("commits", List (uncurry one <$> Map.toAscList (listed discards)))
                , ("more", count (unlisted discards))
                , ("testified", List (commitIdDocument <$> Set.toAscList (testified discards)))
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
        >>= record do
            commits <- Map.fromList <$> field "commits" (aList one)
            more <- field "more" aCount
            Discards commits more . Set.fromList <$> field "testified" (aList (aCommitId methods))
    where
        one = record do
            author' <- field "author" (aPrincipal methods)
            i <- field "digest" (aCommitId methods)
            name <- field "name" (bytesOf mkName)
            bytes <- field "size" aCount
            pure (i, Discard name author' bytes)
