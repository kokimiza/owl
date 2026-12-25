-- | 消費税の判定の集計の行（設計書 6.19.6、FR-RUL-007）。
module Query.Export.AdvisorFigure.ConsumptionTax
    ( consumptionFigures
    )
where

import Data.Maybe (isNothing)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Book (BookState, bookTax)
import Domain.Shared.Money (Money (..), minor)
import Domain.Tax
    ( DeductionEligibility (..)
    , TaxAssessmentInput (..)
    , allTaxAssessments
    , needsReview
    , taxAssessmentDeduction
    , taxAssessmentId
    , taxAssessmentInput
    )
import Query.Export.Document
import Query.Export.Tax
import Query.Export.Value


-- | 記録された消費税の判定の集計。判定がない数字は作らず、要確認の判定が含まれることを示す。
consumptionFigures :: ExportScope -> BookState -> [ExportValue]
consumptionFigures scope state =
    [ ValueObject
        [ ("figure_key", text ("tax:" <> category <> ":" <> rate))
        , ("label", text ("消費税判定の集計 " <> categoryLabel category <> " " <> rateLabel rate))
        , ("account_code", ValueNull)
        , ("account_type", text "consumption-tax-assessment")
        , ("account_type_label", text "消費税判定")
        , ("normal_side_label", text "")
        , ("normal_balance_yen", text "")
        , ("debit_minor", text "")
        , ("credit_minor", text "")
        , ("net_minor", text "")
        , ("taxable_base_yen", text (T.show taxableTotal))
        , ("tax_amount_yen", text (T.show taxTotal))
        , ("deduction_yen", text (T.show deductionTotal))
        , ("currency", text "JPY")
        , ("mapping_status", text "undecided")
        , ("mapping_status_label", text "未確定（推測で欄に当てはめていない）")
        ,
            ( "needs_review_label"
            , text (if reviewCount > 0 then "要確認" else "なし")
            )
        ,
            ( "needs_review_reason"
            , text
                ( if reviewCount > 0
                    then "要確認の税務判定が" <> T.show reviewCount <> "件含まれる"
                    else ""
                )
            )
        ,
            ( "basis"
            , text
                ( "税務判定 "
                    <> T.show (length ids)
                    <> "件："
                    <> T.intercalate ";" (map idText ids)
                )
            )
        ,
            ( "derivation"
            , text "記録された税務判定だけを集計（判定がなければ数字を作らない）。課税標準額・消費税額・控除税額は判定に記録された額の合計。対象期間は取引日で判定し、取引日未記録の判定は含めない"
            )
        ,
            ( "basis_detail"
            , ValueObject
                [ ("assessment_ids", ValueList (map (text . idText) ids))
                , ("needs_review_count", integer (fromIntegral reviewCount))
                ]
            )
        ]
    | ((category, rate), group) <- groupedAssessments
    , let
        taxableTotal = sum [minor amount | a <- group, Just amount <- [taxableAmount (taxAssessmentInput a)]]
        taxTotal = sum [minor amount | a <- group, Just amount <- [taxAmount (taxAssessmentInput a)]]
        deductionTotal =
            sum
                [ minor amount
                | a <- group
                , amount <- case taxAssessmentDeduction a of
                    DeductionEligible eligible -> [eligible]
                    DeductionPartial _ eligible -> [eligible]
                    _ -> []
                ]
        ids = map taxAssessmentId group
        reviewCount = length (filter needsReview group)
    ]
    where
        groupedAssessments =
            Map.toList $
                Map.fromListWith
                    (<>)
                    [ (
                          ( taxCategoryCode (taxCategory input)
                          , maybe "rate-unknown" rationalText (taxRate input)
                          )
                      , [assessment]
                      )
                    | assessment <- allTaxAssessments (bookTax state)
                    , let
                        input = taxAssessmentInput assessment
                    , case taxTransactionDay input of
                        Just day -> inRange scope day
                        Nothing -> isNothing (scopeFrom scope) && isNothing (scopeTo scope)
                    ]
        categoryLabel = \case
            "taxable" -> "課税"
            "non-taxable" -> "非課税"
            "not-subject-to-tax" -> "不課税"
            "export-exempt" -> "輸出免税"
            other -> other
        rateLabel rate
            | rate == "1/10" = "税率10%"
            | rate == "2/25" = "税率8%"
            | rate == "rate-unknown" = "税率未記録"
            | otherwise = "税率" <> rate
