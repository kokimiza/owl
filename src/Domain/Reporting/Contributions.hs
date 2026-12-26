{- | 表示行に寄与した明細と金額（設計書 6.12）。

報告書は、対象の期間のすべての明細を寄与として持つ。1 件ずつの値で持つと、報告書 1 通で帳簿の仕訳と同じほどの
メモリを使うので、機械語の並びに詰める（設計書 12.4）。外からは明細の列に見え、記録の形・要約（ハッシュ）も列のときと同じである。
-}
module Domain.Reporting.Contributions
    ( Contributions
    , packContributions
    , contributionList
    )
where

import Data.Array.Unboxed (UArray, bounds, listArray, (!))
import Data.Data
    ( Constr
    , Data (..)
    , DataType
    , Fixity (Prefix)
    , mkConstr
    , mkDataType
    )
import Data.Int (Int64)
import Data.Word (Word64)

import Data.UUID.Types qualified as UUID

import Domain.Shared.Id (Id (..), LineId (..))
import Domain.Shared.Money (Currency (JPY), Money (..))


{- | 寄与明細の列。中身が同じなら、必ず同じ持ち方になる（'packContributions' だけが作り、列から決まる）。
だから、持ち方の等しさが列の等しさになる。
-}
data Contributions
    = -- | 1 件を 4 語で並べる：仕訳の識別子（2 語）・明細番号・金額（円）
      Packed !(UArray Int Word64)
    | -- | 1 語に収まらない金額を含むので、列のまま持つ
      Listed ![(LineId, Money)]
    deriving stock Eq


instance Show Contributions where
    showsPrec d = showsPrec d . contributionList


-- | 値をたどる処理（書き出し・識別子の収集）には、列を一つ持つものとして見せる（'Data.Map.Map' と同じ形）。
instance Data Contributions where
    gfoldl apply start contributions = start packContributions `apply` contributionList contributions
    gunfold apply start _ = apply (start packContributions)
    toConstr _ = fromListConstr
    dataTypeOf _ = contributionsType


fromListConstr :: Constr
fromListConstr = mkConstr contributionsType "fromList" [] Prefix


contributionsType :: DataType
contributionsType = mkDataType "Domain.Reporting.Contributions.Contributions" [fromListConstr]


packContributions :: [(LineId, Money)] -> Contributions
packContributions contributions
    | all (fitsWord . snd) contributions =
        Packed (listArray (0, wordsPerLine * length contributions - 1) (concatMap wordsOf contributions))
    | otherwise = Listed contributions
    where
        fitsWord (Money currency' amount) =
            currency' == JPY && toInteger (fromInteger amount :: Int64) == amount
        wordsOf (LineId (Id entry) number, Money _ amount) =
            let
                (high, low) = UUID.toWords64 entry
            in
                [high, low, fromIntegral number, fromInteger amount]


wordsPerLine :: Int
wordsPerLine = 4


contributionList :: Contributions -> [(LineId, Money)]
contributionList = \case
    Listed contributions -> contributions
    Packed packed ->
        [ ( LineId (Id (UUID.fromWords64 (packed ! at) (packed ! (at + 1)))) (fromIntegral (packed ! (at + 2)))
          , Money JPY (toInteger (fromIntegral (packed ! (at + 3)) :: Int64))
          )
        | at <- [0, wordsPerLine .. snd (bounds packed)]
        ]
