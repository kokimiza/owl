-- | 規則の適用の条件の表（設計書 6.19）。
module Infrastructure.RuleData.Applicability
    ( ApplicabilityTable (..)
    , documentKindNames
    , acquisitionMethodNames
    , TaxpayerName (..)
    , EffectiveTable (..)
    )
where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Toml.Schema
    ( FromValue (..)
    , ParseTable
    , listOf
    , optKey
    , optKeyOf
    , parseTableFromValue
    , reqKey
    )

import Domain.Evidence
    ( AcquisitionMethod (..)
    , DocumentKind
    , documentKindCode
    , standardDocumentKinds
    )
import Domain.LegalRule
    ( Applicability (..)
    , ConsumptionTaxStatus (..)
    , EffectivePeriod (..)
    , TaxpayerType (..)
    )
import Infrastructure.RuleData.Matcher


newtype ApplicabilityTable = ApplicabilityTable {unApplicability :: Applicability}


instance FromValue ApplicabilityTable where
    fromValue =
        parseTableFromValue
            $ fmap ApplicabilityTable
            $ Applicability
                <$> (maybe [] (map unTaxpayer) <$> optKey "taxpayers")
                <*> namesOf "documents" "document kind" documentKindNames
                <*> namesOf "acquisitions" "acquisition method" acquisitionMethodNames
                <*> optKeyOf
                    "consumption-tax"
                    (enum "consumption tax status" [("taxable", TaxableBusiness), ("exempt", ExemptBusiness)])
        where
            namesOf key what table = fromMaybe [] <$> optKeyOf key (listOf (const (enum what table)))


-- | 規則の対象にできる書類の種類の名前（自由記述の 'OtherBusinessDocument' は規則の対象にしない）。
documentKindNames :: [(Text, DocumentKind)]
documentKindNames = [(documentKindCode kind, kind) | kind <- standardDocumentKinds]


-- | 規則の対象にできる取得経路の名前（自由記述の 'OtherAcquisition' は規則の対象にしない）。
acquisitionMethodNames :: [(Text, AcquisitionMethod)]
acquisitionMethodNames =
    [ ("electronic-transaction", ElectronicTransaction)
    , ("email-attachment", EmailAttachment)
    , ("email-body", EmailBody)
    , ("web-download", WebDownload)
    , ("e-invoice", EInvoice)
    , ("paper-original", PaperOriginal)
    , ("scanned-paper", ScannedPaper)
    , ("manual-import", ManualImport)
    , ("external-system-import", ExternalSystemImport)
    ]


newtype TaxpayerName = TaxpayerName {unTaxpayer :: TaxpayerType}


instance FromValue TaxpayerName where
    fromValue =
        fmap TaxpayerName
            . enum
                "taxpayer"
                [ ("individual", IndividualBusiness)
                , ("corporation", Corporation)
                , ("non-business", NonBusinessIndividual)
                ]


newtype EffectiveTable = EffectiveTable {unEffective :: EffectivePeriod}


instance FromValue EffectiveTable where
    fromValue =
        parseTableFromValue
            $ fmap EffectiveTable
            $ EffectivePeriod
                <$> reqKey "enacted-on"
                <*> reqKey "applies-from"
                <*> (optKey "applies-until" :: ParseTable l (Maybe Day))
