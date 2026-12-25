-- | 予算予実の行と区分ごとの集計（設計書 6.24.5、FR-MGT-005）。
module Query.BudgetVarianceView.Row
    ( VarianceFavorability (..)
    , favorabilityOf
    , BudgetVarianceRow (..)
    , BudgetCategoryTotal (..)
    , BudgetVarianceView (..)
    )
where

import Data.Text (Text)

import Domain.Book.Account (AccountType (..), Side (..))
import Domain.Management (BudgetCellKey (..))
import Domain.Management.Tags (BudgetId, DepartmentId)


-- | 差異の好ましさ。区分で向きが決まらないものは中立とする。
data VarianceFavorability
    = FavorableVariance
    | UnfavorableVariance
    | OnBudgetVariance
    | NeutralVariance
    deriving stock (Eq, Ord, Show)


favorabilityOf :: Maybe AccountType -> Integer -> VarianceFavorability
favorabilityOf accountType' variance
    | variance == 0 = OnBudgetVariance
    | otherwise = case accountType' of
        Just Income
            | variance > 0 -> FavorableVariance
            | otherwise -> UnfavorableVariance
        Just Expense
            | variance < 0 -> FavorableVariance
            | otherwise -> UnfavorableVariance
        _ -> NeutralVariance


data BudgetVarianceRow = BudgetVarianceRow {
    bvrCell :: BudgetCellKey
    , bvrAccountCode :: Text
    , bvrAccountName :: Text
    , bvrAccountType :: Maybe AccountType
    , bvrNormalSide :: Side
    , bvrDepartmentId :: Maybe DepartmentId
    , bvrDepartmentName :: Maybe Text
    , bvrOfficeName :: Maybe Text
    , bvrDimensionLabels :: [(Text, Text)]
    -- ^ 分析軸の名前と値の名前（生の割当は出さない）。
    , bvrBudget :: Integer
    , bvrActual :: Integer
    , bvrVariance :: Integer
    , bvrVarianceRatio :: Maybe Rational
    -- ^ 差異／予算。予算が0なら 'Nothing'。
    , bvrAchievementRatio :: Maybe Rational
    -- ^ 実績／予算。予算が0なら 'Nothing'。
    , bvrFavorability :: VarianceFavorability
    , bvrCumulativeBudget :: Integer
    -- ^ 同じ科目・割当の、その期間までの予算累計。
    , bvrCumulativeActual :: Integer
    , bvrRemainingBudget :: Integer
    -- ^ 残予算 = 全期間の予算 − 累計実績。
    , bvrLandingForecast :: Integer
    -- ^ 着地見込み = 累計実績 ＋ 残期間の予算。
    , bvrPriorYearActual :: Integer
    -- ^ 前年同月の実績（なければ0）。
    }
    deriving stock (Eq, Show)


-- | 区分（収益・費用など）ごとの集計。区分を混ぜた合計は作らない。
data BudgetCategoryTotal = BudgetCategoryTotal {
    bctType :: Maybe AccountType
    , bctBudget :: Integer
    , bctActual :: Integer
    , bctVariance :: Integer
    , bctAchievementRatio :: Maybe Rational
    }
    deriving stock (Eq, Show)


data BudgetVarianceView = BudgetVarianceView {
    bvvBudget :: BudgetId
    , bvvFiscalYear :: Text
    , bvvEditionLabel :: Text
    , bvvEditionIndex :: Int
    -- ^ 版の番号（0始まり）。
    , bvvEditionCount :: Int
    , bvvIncludesDrafts :: Bool
    , bvvRows :: [BudgetVarianceRow]
    , bvvCategoryTotals :: [BudgetCategoryTotal]
    }
    deriving stock (Eq, Show)
