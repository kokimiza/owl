-- | 管理会計の画面の、数と語の整え方。
module Interface.Presenter.Management.Budget.Format
    ( periodText
    , categoryName
    , sideName
    , favorabilityText
    , signedDigits
    , percentText
    , signedPercentText
    , decimalText
    , rationalText
    )
where

import Data.Ratio (denominator, numerator)
import Data.Text (Text)

import Data.Text qualified as T

import Domain.Book.Account (AccountType (..), Side (..))
import Domain.Management.Tags
    ( PeriodKey
    , periodKeyMonth
    , periodKeyYear
    )
import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Management.Budget (ManagementText (..), managementText)
import Interface.Catalog.Token (decimalPoint, minusSign, percentSign, plusSign)
import Query.BudgetVarianceView (VarianceFavorability (..))


periodText :: Language -> PeriodKey -> Text
periodText lang period =
    managementText lang $
        CommonPeriod
            (T.show (periodKeyYear period))
            (T.show (periodKeyMonth period))


categoryName :: Language -> Maybe AccountType -> Text
categoryName lang = \case
    Just Asset -> managementText lang CommonCategoryAsset
    Just Liability -> managementText lang CommonCategoryLiability
    Just Equity -> managementText lang CommonCategoryEquity
    Just Income -> managementText lang CommonCategoryIncome
    Just Expense -> managementText lang CommonCategoryExpense
    Nothing -> managementText lang CommonCategoryUnknown


sideName :: Language -> Side -> Text
sideName lang = \case
    Debit -> managementText lang CommonSideDebit
    Credit -> managementText lang CommonSideCredit


favorabilityText :: Language -> VarianceFavorability -> Text
favorabilityText lang = \case
    FavorableVariance -> managementText lang BudgetFavorable
    UnfavorableVariance -> managementText lang BudgetUnfavorable
    OnBudgetVariance -> managementText lang BudgetOnBudget
    NeutralVariance -> managementText lang BudgetNeutral


signedDigits :: Integer -> Text
signedDigits amount
    | amount > 0 = plusSign <> groupDigits amount
    | otherwise = groupDigits amount


-- | 比率を小数1桁の%にする（例：120.0%）。
percentText :: Rational -> Text
percentText ratio =
    decimalText (fromRational (ratio * 100)) <> percentSign


signedPercentText :: Rational -> Text
signedPercentText ratio
    | ratio > 0 = plusSign <> percentText ratio
    | otherwise = percentText ratio


decimalText :: Double -> Text
decimalText value =
    let
        scaled = round (value * 10) :: Integer
        sign = if scaled < 0 then minusSign else mempty
        absolute = abs scaled
    in
        sign
            <> groupDigits (absolute `div` 10)
            <> decimalPoint
            <> T.show (absolute `mod` 10)


-- | 有理数を整数なら桁区切り、そうでなければ小数1桁で示す。
rationalText :: Rational -> Text
rationalText value
    | denominator' == 1 = groupDigits numerator'
    | otherwise = decimalText (fromRational value)
    where
        numerator' = numerator value
        denominator' = denominator value
