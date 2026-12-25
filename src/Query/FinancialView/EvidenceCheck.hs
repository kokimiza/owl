-- | 証憑の確認の一覧
module Query.FinancialView.EvidenceCheck
    ( EvidenceCheckRow (..)
    , evidenceCheckRows
    )
where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Domain.Book (BookState, bookCounterparties, bookEvidence)
import Domain.Evidence
    ( DocumentFields (..)
    , EvidenceId
    , EvidenceStatus (..)
    , FieldReading (..)
    , LinkStatus (..)
    , TaxRateAmount (..)
    , documentKindCode
    , evidenceCounterparty
    , evidenceId
    , evidenceKind
    , evidenceStatus
    , findAllEvidence
    , findAllLinks
    , linkStatus
    , linkedEvidence
    , readField
    )
import Domain.Master.Counterparty (counterpartyContent, counterpartyName, findCounterparty)
import Domain.Shared.Money (minor)


data EvidenceCheckRow = EvidenceCheckRow {
    evidenceCheckId :: EvidenceId
    , evidenceCheckKind :: Text
    , evidenceCheckStatus :: EvidenceStatus
    , evidenceCheckCounterparty :: Maybe Text
    , evidenceCheckDate :: Maybe Day
    , evidenceCheckAmount :: Maybe Integer
    , evidenceCheckTax :: [(Rational, Integer, Integer)]
    , evidenceCheckConfirmed :: Bool
    , evidenceCheckLinkedCount :: Int
    }
    deriving stock (Eq, Show)


evidenceCheckRows :: BookState -> [EvidenceCheckRow]
evidenceCheckRows state = map rowOf (findAllEvidence (bookEvidence state))
    where
        rowOf evidence =
            EvidenceCheckRow
                (evidenceId evidence)
                (documentKindCode (evidenceKind evidence))
                (evidenceStatus evidence)
                ( counterpartyName . counterpartyContent
                    <$> (evidenceCounterparty evidence >>= flip findCounterparty (bookCounterparties state))
                )
                (confirmedValue (readField dfTransactionDate evidence))
                (minor <$> confirmedValue (readField dfAmount evidence))
                [ (traRate tax, minor (traTaxableAmount tax), minor (traTaxAmount tax))
                | tax <- fromMaybe [] (confirmedValue (readField dfTaxBreakdown evidence))
                ]
                (case readField dfAmount evidence of ConfirmedValue _ -> True; _ -> False)
                ( length
                    [ link
                    | link <- findAllLinks (bookEvidence state)
                    , linkedEvidence link == evidenceId evidence
                    , linkStatus link == Linked
                    ]
                )
        confirmedValue = \case
            ConfirmedValue value -> Just value
            _ -> Nothing
