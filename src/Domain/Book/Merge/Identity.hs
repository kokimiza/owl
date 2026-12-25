-- | 統合 Tx の身元（設計書 9.3.3）。どの端末が統合しても同じ ID になる。
module Domain.Book.Merge.Identity
    ( mergeRule
    , mergeTxId
    , mergePeer
    , mergeEpoch
    )
where

import Data.Bits ((.&.), (.|.))
import Data.List (sortOn)
import Data.Text (Text)
import Data.Word (Word32)

import Data.Text qualified as T
import Data.Text.Read qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Membership (PeerId)
import Domain.Shared.Digest (TxDigest, digestHex, sha256Text)
import Domain.Shared.Epoch (Epoch, genesisEpoch)
import Domain.Shared.Id (Id (..), Kind (KTx))


-- | 統合規則の名前と版。
mergeRule :: Text
mergeRule = "owl-merge/1"


-- | 統合 Tx を書いた端末として記録する値。どの端末が統合しても同じ内容になるよう、実際の端末を書かない。
mergePeer :: PeerId
mergePeer = Id UUID.nil


-- | 統合 Tx に記録する Epoch。統合した時点の Epoch を混ぜない。
mergeEpoch :: Epoch
mergeEpoch = genesisEpoch


{- | 統合 Tx の ID：規則と、Tx ID 順に並べた親の (ID, TxDigest) の列から UUIDv8 を導く。
主体・端末・署名・到着時刻は混ぜない。
-}
mergeTxId :: [(Id 'KTx, TxDigest)] -> Id 'KTx
mergeTxId parents =
    Id
        ( UUID.fromWords
            (word 0)
            (word 1 .&. 0xffff0fff .|. 0x8000)
            (word 2 .&. 0x3fffffff .|. 0x80000000)
            (word 3)
        )
    where
        material =
            T.intercalate "\n" $
                "owl/merge-id/1"
                    : mergeRule
                    : [UUID.toText u <> " " <> digestHex d | (Id u, d) <- sortOn fst parents]
        hex = digestHex (sha256Text material)
        -- 要約は 64 桁の 16 進数なので、先頭の 32 桁は必ず読める
        word :: Int -> Word32
        word n = either (const 0) fst (T.hexadecimal (T.take 8 (T.drop (8 * n) hex)))
