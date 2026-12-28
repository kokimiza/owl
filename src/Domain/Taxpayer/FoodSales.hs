{- | 飲食料品の税率の引下げの間の、仕入税額の計算の特例（設計書 6.18.2、FR-TXP-003）。

簡易課税と 2 割特例・3 割特例では、引下げの対象の飲食料品の売上税額と同じ額を仕入税額とする。
対象の期間と出典は規則のデータが持つ。OWL は納付する税額を計算しないので、当てはまる規則と期間を示すために使う。
-}
module Domain.Taxpayer.FoodSales
    ( FoodSalesMeasure (..)
    , findFoodSalesMeasure
    )
where

import Data.Maybe (listToMaybe)
import Data.Time.Calendar (Day)

import Domain.LegalRule
    ( EffectivePeriod (..)
    , LegalRule (..)
    , LegalRuleState
    , RuleId
    , checkedVersions
    , constantRuleId
    )
import Domain.Shared.DateRange (rangeEnd, rangeStart)
import Domain.Taxpayer.Method (ConsumptionTaxMethod (..))
import Domain.Taxpayer.Profile


-- | 当てはまる規則と、課税期間のうち特例の対象になる最初の日と最後の日。
data FoodSalesMeasure = FoodSalesMeasure {
    measureRule :: LegalRule
    , measureFrom :: Day
    , measureUntil :: Day
    }
    deriving stock (Eq, Show)


-- | 課税期間と計算方式に当てはまる特例。課税期間が特例の期間と重ならない・免税事業者・本則課税なら 'Nothing'。
findFoodSalesMeasure
    :: LegalRuleState -> PeriodProfile -> ConsumptionTaxMethod -> Maybe FoodSalesMeasure
findFoodSalesMeasure rules profile method
    | profileConsumptionTax profile /= TaxableBusiness = Nothing
    | otherwise = do
        rule <- measureRuleId method
        listToMaybe (reverse [m | law <- checkedVersions rule rules, m <- overlap law])
    where
        range = profileRange profile
        overlap law =
            [ FoodSalesMeasure law from until'
            | let
                from = max (rangeStart range) (appliesFrom (effective law))
                until' = maybe id min (appliesUntil (effective law)) (rangeEnd range)
            , from <= until'
            ]


measureRuleId :: ConsumptionTaxMethod -> Maybe RuleId
measureRuleId = \case
    GeneralTaxation -> Nothing
    SimplifiedTaxation -> Just (constantRuleId "consumption-tax.simplified.reduced-food")
    SpecialTwoTenths -> Just specials
    SpecialThreeTenths -> Just specials
    where
        specials = constantRuleId "consumption-tax.special.reduced-food"
