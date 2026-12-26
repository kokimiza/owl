-- | 表示行ごとの寄与明細（設計書 6.12.5）。報告書には保存せず、基準 Tx の時点の台帳から計算する。
module Domain.Reporting.Breakdown
    ( Breakdown
    , breakdownOf
    , breakdownLines
    , directContributions
    , allContributions
    )
where

import Data.List (sort)
import Data.Map.Strict (Map)

import Data.Map.Strict qualified as Map

import Domain.Reporting.Contributions
import Domain.Reporting.Error
import Domain.Reporting.Figure
import Domain.Shared.Id (LineId)
import Domain.Shared.Money (Money)


{- | 行（科目か、導出した行）ごとの、その行に直接寄与した明細。

行の木によらないので、組替えで科目が動いても、修正で影響額が加わっても、同じ報告書の版どうしで変わらない。
-}
newtype Breakdown = Breakdown (Map ReportLine Contributions)
    deriving stock (Eq, Show)


-- | 明細のない行は持たない（持ち方を一つにする）。
breakdownOf :: Map ReportLine [(LineId, Money)] -> Breakdown
breakdownOf = Breakdown . Map.map (packContributions . sort) . Map.filter (not . null)


breakdownLines :: Breakdown -> [(ReportLine, [(LineId, Money)])]
breakdownLines (Breakdown parts) = Map.toList (Map.map contributionList parts)


-- | 表示行に直接寄与した明細（子の行の分は含めない）。
directContributions :: Breakdown -> Figure -> [(LineId, Money)]
directContributions (Breakdown parts) figure = foldMap contributionList (Map.lookup (figureLine figure) parts)


-- | 表示行と、その子孫の行に寄与したすべての明細。
allContributions :: Breakdown -> Figure -> [(LineId, Money)]
allContributions breakdown = sort . concatMap (directContributions breakdown) . figureWithDescendants
