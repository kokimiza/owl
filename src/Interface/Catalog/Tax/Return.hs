{-# LANGUAGE TemplateHaskell #-}

{- | 文言：申告の記録（FR-AMD-004、設計書 6.30）。
文言の正本は @messages/tax/return/@ の JSON 定義。
-}
module Interface.Catalog.Tax.Return
    ( ReturnText (..)
    , returnText
    , filedTaxText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Domain.TaxReturn (FiledTax (..))
import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/tax/return"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


data ReturnText
    = NoReturns
    | IdColumn
    | TaxColumn
    | PeriodColumn
    | KindColumn
    | FiledOnColumn
    | ReportColumn
    | RecordedColumn
    | StatusColumn
    | FirstReturn
    | AmendsReturn Text
    | CorrectsReturn Text
    | Standing
    | AmendedBy Text
    | Withdrawn Text
    | NoReport
    | NoTx
    | ListSeparator
    | RecordNote
    deriving stock (Eq, Show)


returnText :: Language -> ReturnText -> Text
returnText lang = \case
    NoReturns -> none locale
    IdColumn -> columnId locale
    TaxColumn -> columnTax locale
    PeriodColumn -> columnPeriod locale
    KindColumn -> columnKind locale
    FiledOnColumn -> columnFiledOn locale
    ReportColumn -> columnReport locale
    RecordedColumn -> columnRecorded locale
    StatusColumn -> columnStatus locale
    FirstReturn -> kindInitial locale
    AmendsReturn original -> kindAmended locale original
    CorrectsReturn original -> kindCorrected locale original
    Standing -> statusStanding locale
    AmendedBy later -> statusAmendedBy locale later
    Withdrawn reason -> statusWithdrawn locale reason
    NoReport -> noReport locale
    NoTx -> noTx locale
    ListSeparator -> listSeparator locale
    RecordNote -> note locale
    where
        locale = localeOf lang


filedTaxText :: Language -> FiledTax -> Text
filedTaxText lang = \case
    IncomeTax -> taxIncome locale
    ConsumptionTax -> taxConsumption locale
    CorporateTax -> taxCorporate locale
    ResidentTax -> taxResident locale
    BusinessTax -> taxBusiness locale
    DepreciableAssetTax -> taxDepreciableAsset locale
    where
        locale = localeOf lang
