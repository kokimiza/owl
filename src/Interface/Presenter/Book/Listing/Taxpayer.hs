-- | 納税者の課税期間ごとの記録
module Interface.Presenter.Book.Listing.Taxpayer
    ( presentTaxpayer
    , presentTaxpayerHistory
    , profileTable
    , methodText
    )
where

import Data.Maybe (listToMaybe)
import Data.Text (Text)

import Data.Text qualified as T

import Domain.Book
import Domain.LegalRule
import Domain.Master.Counterparty (registrationNumberText)
import Domain.Shared.DateRange (rangeEnd, rangeStart)
import Domain.Taxpayer.FoodSales (findFoodSalesMeasure)
import Interface.Catalog.Cli.Listing
import Interface.Catalog.Language (Language)
import Interface.Presenter.Book.Listing.Common
import Interface.Presenter.Taxpayer.Method (presentEligibility, presentFoodSalesMeasure)

import Domain.LegalRule qualified as Rule
import Domain.Taxpayer qualified as Tax


-- 納税者 ---------------------------------------------------------------------

presentTaxpayer :: Language -> BookState -> [Text]
presentTaxpayer lang state = case Tax.findTaxpayer (bookTaxpayer state) of
    Nothing -> [say lang NoTaxpayer]
    Just taxpayer ->
        pairs
            lang
            [ (LegalNameColumn, Tax.legalName (Tax.taxpayerContent taxpayer))
            , (BusinessNameColumn, orNone lang id (Tax.businessName (Tax.taxpayerContent taxpayer)))
            ]
            <> profileTable lang [(p, method p taxpayer, Nothing) | p <- Tax.currentProfiles taxpayer]
            <> concat
                [ say lang (Pair (Tax.taxPeriodText (Tax.profilePeriod p)) (methodText lang (Just m)))
                    : presentEligibility lang state (Just (Tax.methodEligibility m))
                        <> presentFoodSalesMeasure
                            lang
                            (findFoodSalesMeasure (bookLegalRules state) p (Tax.selectedMethod (Tax.methodSelection m)))
                | p <- Tax.currentProfiles taxpayer
                , Just m <- [method p taxpayer]
                ]
    where
        method p = listToMaybe . Tax.methodHistory (Tax.profilePeriod p)


-- | 課税期間ごとの記録の履歴（訂正した記録と理由を残す。新しい記録が先頭）。
presentTaxpayerHistory :: Language -> BookState -> [Text]
presentTaxpayerHistory lang state = case Tax.findTaxpayer (bookTaxpayer state) of
    Nothing -> [say lang NoTaxpayer]
    Just taxpayer ->
        profileTable
            lang
            [ (Tax.recordedProfile r, Nothing, Tax.recordedCorrection r)
            | p <- Tax.currentProfiles taxpayer
            , r <- Tax.profileHistory (Tax.profilePeriod p) taxpayer
            ]
            <> table
                lang
                [PeriodColumn, MethodColumn, RuleSetColumn]
                [ [ Tax.taxPeriodText (Tax.methodPeriod m)
                  , methodText lang (Just m)
                  , ruleSetVersionText (Tax.methodRules m)
                  ]
                | p <- Tax.currentProfiles taxpayer
                , m <- Tax.methodHistory (Tax.profilePeriod p) taxpayer
                ]


profileTable :: Language -> [(Tax.PeriodProfile, Maybe Tax.TaxPeriodMethod, Maybe reason)] -> [Text]
profileTable lang rows =
    table
        lang
        [ PeriodColumn
        , FromColumn
        , ToColumn
        , TaxpayerTypeColumn
        , FilingColumn
        , ConsumptionTaxColumn
        , InvoiceColumn
        , MethodColumn
        , BaseTaxableColumn
        , BaseSalesColumn
        , RuleSetColumn
        ]
        [ [ Tax.taxPeriodText (Tax.profilePeriod p)
          , T.show (rangeStart (Tax.profileRange p))
          , T.show (rangeEnd (Tax.profileRange p))
          , taxpayerText lang case Tax.profileTaxpayerType p of
                Rule.IndividualBusiness -> IndividualType
                Rule.Corporation -> CorporationType
                Rule.NonBusinessIndividual -> NonBusinessType
          , taxpayerText lang case Tax.profileFiling p of
                Tax.BlueReturn -> BlueFiling
                Tax.WhiteReturn -> WhiteFiling
                Tax.NoBusinessFiling -> NotJudgedByBusinessRules
          , taxpayerText lang case Tax.profileConsumptionTax p of
                TaxableBusiness -> TaxableStatus
                ExemptBusiness -> ExemptStatus
                NotInBusiness -> NotJudgedByBusinessRules
          , case Tax.profileInvoice p of
                Tax.Registered number on -> joinedText [registrationNumberText number, T.show on]
                Tax.NotRegistered -> taxpayerText lang NotRegisteredInvoice
          , if Tax.profileTaxpayerType p == Rule.NonBusinessIndividual
                then taxpayerText lang NotJudgedByBusinessRules
                else methodText lang method
          , orNone lang yen (Tax.profileBaseTaxableSales p)
          , orNone lang yen (Tax.profileBaseSales p)
          , ruleSetVersionText (Tax.profileRules p)
          ]
        | (p, method, _) <- rows
        ]


methodText :: Language -> Maybe Tax.TaxPeriodMethod -> Text
methodText lang = \case
    Nothing -> taxpayerText lang MethodUndecided
    Just m -> taxpayerText lang case Tax.selectedMethod (Tax.methodSelection m) of
        Tax.GeneralTaxation -> GeneralMethod
        Tax.SimplifiedTaxation -> SimplifiedMethod
        Tax.SpecialTwoTenths -> TwoTenthsMethod
        Tax.SpecialThreeTenths -> ThreeTenthsMethod
