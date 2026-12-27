{- | プレゼンター：消費税の計算方式の評価（FR-TXP-003）。

法令に基づく判定なので、規則の版・出典・一次資料の確認日を必ず添え（設計書 11.5、6.19.3）、
税務当局の判断ではないことを示す。
-}
module Interface.Presenter.Taxpayer.Method
    ( presentEligibility
    , presentFoodSalesMeasure
    )
where

import Data.Text (Text)

import Domain.Book (BookState, bookLegalRules)
import Domain.LegalRule (LegalRule, LegalRuleRef (..), findAdoptedRule)
import Domain.Taxpayer (MethodEligibility (..))
import Domain.Taxpayer.FoodSales (FoodSalesMeasure (..))
import Interface.Catalog.Language (Language)
import Interface.Catalog.Taxpayer.Method
import Interface.Presenter.LegalRule.Review (RuleBasisRow (..), presentRuleBasis)


-- | 飲食料品の売上げの特例：対象の日と、規則・出典・一次資料の確認日。当てはまらなければ何も示さない。
presentFoodSalesMeasure :: Language -> Maybe FoodSalesMeasure -> [Text]
presentFoodSalesMeasure lang = foldMap \measure ->
    foodSalesText lang (measureFrom measure) (measureUntil measure)
        : ruleBasis lang (measureRule measure)


ruleBasis :: Language -> LegalRule -> [Text]
ruleBasis lang rule = [basisRule row, basisSource row, basisCheck row]
    where
        row = presentRuleBasis lang rule


presentEligibility :: Language -> BookState -> Maybe MethodEligibility -> [Text]
presentEligibility lang state = \case
    Nothing -> [verdictText lang VerdictUnknown]
    Just eligibility ->
        let
            (verdict, refs) = case eligibility of
                Eligible rs _ -> (VerdictEligible, rs)
                NotEligible rs _ -> (VerdictNotEligible, rs)
                MethodNeedsReview rs _ -> (VerdictNeedsReview, rs)
        in
            verdictText lang verdict : concatMap basis refs <> [notAuthorityText lang]
    where
        basis (LegalRuleRef i version _) =
            foldMap
                (ruleBasis lang)
                (findAdoptedRule i version (bookLegalRules state))
