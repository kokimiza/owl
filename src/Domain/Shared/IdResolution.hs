{- | 短縮 ID の解決（設計書 5.2）。候補が一意に定まらない参照は拒否する。
誤った仕訳や証憑を参照しないことを最優先とする（FR-TRC-001, UX-015）。
-}
module Domain.Shared.IdResolution
    ( ResolutionResult (..)
    , resolveId
    , displayIdAmong
    , displaySuffixAmong
    , displayRecordAmong
    )
where

import Data.Array (accumArray, (!))
import Data.Bits (countTrailingZeros, shiftL, shiftR, xor, (.&.), (.|.))
import Data.Char (isAsciiUpper, isHexDigit)
import Data.Containers.ListUtils (nubOrd)
import Data.Data (Data)
import Data.List (sort)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Word (Word64, byteSwap64)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Shared.Id


data ResolutionResult k
    = Resolved (Id k)
    | Ambiguous [Id k]
    | NotFound
    | TooShort
    | WrongKind Text
    | Malformed
    deriving stock (Data, Eq, Generic, Show)


-- | 受け付ける形：正式な UUID、@接頭辞-末尾桁@、末尾 6 桁以上の 16 進数。
resolveId :: forall k. HasPrefix k => Text -> [Id k] -> ResolutionResult k
resolveId input known = case UUID.fromText (T.toLower input) of
    Just u -> if Id u `elem` known then Resolved (Id u) else NotFound
    Nothing -> case T.breakOn "-" input of
        (p, rest)
            | not (T.null rest) ->
                if T.all isAsciiUpper p && not (T.null p)
                    then if p == prefix (Proxy @k) then bySuffix (T.drop 1 rest) else WrongKind p
                    else Malformed
        _ -> bySuffix input
    where
        bySuffix s0
            | T.null s || not (T.all isHexDigit s) = Malformed
            | T.length s < 6 = TooShort
            | otherwise = case sort (nubOrd [i | i <- known, s `T.isSuffixOf` hex i]) of
                [] -> NotFound
                [i] -> Resolved i
                is -> Ambiguous is
            where
                s = T.toLower s0


{- | 末尾 8 桁で表示し、他の識別子と衝突する場合に限り一意になるまで桁を増やす。

@displayIdAmong known@ は組分け（'displaySuffixAmong'）を一度だけ作り、表示する識別子ごとに全件と比べない（@owl log@ の
ように多くの識別子を表示するときは、部分適用した関数を使い回す）。
-}
displayIdAmong :: forall k. HasPrefix k => [Id k] -> Id k -> Text
displayIdAmong known = \(Id u) -> prefix (Proxy @k) <> "-" <> suffix u
    where
        suffix = displaySuffixAmong [u | Id u <- known]


{- | 記録の識別子の表示。種類の接頭辞が分かれば付け（@JE-…@）、末尾の桁は @known@ の中で一意にする。
@owl log@ の対象のように、種類の違う記録を並べて示すときに使う。
-}
displayRecordAmong :: [UUID.UUID] -> Maybe Text -> UUID.UUID -> Text
displayRecordAmong known = \kind u -> maybe id (\p digits -> p <> "-" <> digits) kind (suffix u)
    where
        suffix = displaySuffixAmong known


{- | 種類の分からない識別子（記録の ID）の、@known@ の中で一意な末尾の 16 進の桁（8 桁以上）。
'resolveId' と @owl log@ は末尾の桁だけでも受け付ける。

8 桁より多く要るのは、末尾の 8 桁が同じ相手がいるときだけなので、その相手と必ず同じ組になるように分け
（'groupOf'）、組の中とだけ比べる。組の中の並べ替えは、その組の識別子を表示するときに初めて行う。一件を表示する
ために全件を並べ替えない（記録のたびに、帳簿のすべての仕訳の中で一意な表示を作る）。
-}
displaySuffixAmong :: [UUID.UUID] -> UUID.UUID -> Text
displaySuffixAmong known = \u -> T.takeEnd (digits (UUID.toWords64 u)) (T.filter (/= '-') (UUID.toText u))
    where
        groups =
            (\members -> Map.fromList [(reversedDigits w, w) | w <- members])
                <$> accumArray (flip (:)) [] (0, 0xFFF) [(groupOf w, w) | w <- map UUID.toWords64 known]
        -- 他の識別子と末尾で一致する最大の桁数より 1 桁多く。16 進の桁を逆に並べた値の順では、末尾で最も長く
        -- 一致する相手は、その識別子の直前か直後にある
        digits w =
            let
                members = groups ! groupOf w
                key = reversedDigits w
                neighbours = [n | Just (_, n) <- [Map.lookupLT key members, Map.lookupGT key members]]
            in
                min 32 (maximum (8 : [sharedLowDigits w n + 1 | n <- neighbours]))


{- | 識別子を分ける組（0〜4095）。末尾の 8 桁だけで決まり、末尾の桁に規則があっても散らばるように、奇数を掛けた値の
上位の桁を使う。
-}
groupOf :: (Word64, Word64) -> Int
groupOf (_, low) = fromIntegral ((((low .&. 0xFFFFFFFF) * 0x9E3779B1) `shiftR` 20) .&. 0xFFF)


-- | 128 ビットの値の 16 進の桁を逆に並べたもの（末尾の一致が先頭の一致になり、並びの隣が最も長く一致する）。
reversedDigits :: (Word64, Word64) -> (Word64, Word64)
reversedDigits (high, low) = (reverseNibbles low, reverseNibbles high)
    where
        reverseNibbles x =
            let
                bytes = byteSwap64 x
            in
                ((bytes .&. 0x0F0F0F0F0F0F0F0F) `shiftL` 4) .|. ((bytes `shiftR` 4) .&. 0x0F0F0F0F0F0F0F0F)


-- | 二つの 128 ビットの値が、16 進の下位の桁で一致する桁数。
sharedLowDigits :: (Word64, Word64) -> (Word64, Word64) -> Int
sharedLowDigits (high, low) (high', low')
    | low /= low' = countTrailingZeros (xor low low') `div` 4
    | otherwise = 16 + countTrailingZeros (xor high high') `div` 4


hex :: Id k -> Text
hex (Id u) = T.filter (/= '-') (UUID.toText u)
