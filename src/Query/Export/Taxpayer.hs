-- | 納税者と課税期間の属性の出力
module Query.Export.Taxpayer
    ( taxpayerValue
    , profileHistoryValue
    , profileValue
    )
where

import Data.List (sortOn)

import Data.Text qualified as T

import Domain.Book (BookState, bookLegalRules, bookTaxpayer)
import Domain.LegalRule (LegalRuleState, ruleSetVersionText)
import Domain.Master.Counterparty (registrationNumberText)
import Domain.Shared.DateRange (rangeEnd, rangeStart)
import Domain.Shared.Reason (reasonToText)
import Domain.Taxpayer
    ( InvoiceRegistration (..)
    , PeriodProfile (..)
    , ProfileRecord (..)
    , TaxPeriodMethod (..)
    , Taxpayer
    , TaxpayerInput (..)
    , currentProfiles
    , findTaxpayer
    , methodHistory
    , profileHistory
    , selectedMethod
    , taxPeriodText
    , taxpayerContent
    , taxpayerId
    )
import Domain.Taxpayer.FoodSales (FoodSalesMeasure (..), findFoodSalesMeasure)
import Query.Export.Document
import Query.Export.LegalRule (legalRuleValue)
import Query.Export.Value


taxpayerValue :: BookState -> ExportValue
taxpayerValue state = case findTaxpayer (bookTaxpayer state) of
    Nothing -> ValueNull
    Just taxpayer ->
        ValueObject
            [ ("id", text (idText (taxpayerId taxpayer)))
            , ("legal_name", text (legalName (taxpayerContent taxpayer)))
            , ("business_name", maybeText (businessName (taxpayerContent taxpayer)))
            ,
                ( "profiles"
                , ValueList
                    [ profileHistoryValue (bookLegalRules state) taxpayer profile
                    | profile <- sortOn profilePeriod (currentProfiles taxpayer)
                    ]
                )
            ]


profileHistoryValue :: LegalRuleState -> Taxpayer -> PeriodProfile -> ExportValue
profileHistoryValue rules taxpayer profile =
    ValueObject
        [ ("tax_period", text (taxPeriodText (profilePeriod profile)))
        ,
            ( "history"
            , ValueList
                [ ValueObject
                    [ ("profile", profileValue (recordedProfile record))
                    , ("correction_reason", maybeText (reasonToText <$> recordedCorrection record))
                    ]
                | record <- profileHistory (profilePeriod profile) taxpayer
                ]
            )
        ,
            ( "methods"
            , ValueList
                [ ValueObject
                    [ ("method", text (T.pack (show (selectedMethod (methodSelection method)))))
                    , ("eligibility", text (T.pack (show (methodEligibility method))))
                    , ("rule_set_version", text (ruleSetVersionText (methodRules method)))
                    ,
                        ( "food_sales_measure"
                        , maybe
                            ValueNull
                            foodSalesValue
                            (findFoodSalesMeasure rules profile (selectedMethod (methodSelection method)))
                        )
                    ]
                | method <- methodHistory (profilePeriod profile) taxpayer
                ]
            )
        ]


-- | 簡易課税・2 割特例・3 割特例の、飲食料品の売上げの特例。規則と出典を添える。
foodSalesValue :: FoodSalesMeasure -> ExportValue
foodSalesValue measure =
    ValueObject
        [ ("from", text (dayText (measureFrom measure)))
        , ("to", text (dayText (measureUntil measure)))
        , ("description", text "税率の引下げの対象の飲食料品の売上税額と同じ額を、仕入税額とする")
        , ("rule", legalRuleValue (measureRule measure))
        ]


profileValue :: PeriodProfile -> ExportValue
profileValue profile =
    ValueObject
        [ ("from", text (dayText (rangeStart (profileRange profile))))
        , ("to", text (dayText (rangeEnd (profileRange profile))))
        , ("taxpayer_type", text (T.pack (show (profileTaxpayerType profile))))
        , ("filing", text (T.pack (show (profileFiling profile))))
        , ("consumption_tax", text (T.pack (show (profileConsumptionTax profile))))
        ,
            ( "invoice_registration"
            , case profileInvoice profile of
                Registered number day ->
                    statusObject
                        "registered"
                        [ ("number", text (registrationNumberText number))
                        , ("registered_on", text (dayText day))
                        ]
                NotRegistered -> statusObject "not-registered" []
            )
        , ("rule_set_version", text (ruleSetVersionText (profileRules profile)))
        , ("base_taxable_sales_minor", maybeText (moneyMinor <$> profileBaseTaxableSales profile))
        , ("base_sales_minor", maybeText (moneyMinor <$> profileBaseSales profile))
        ]
