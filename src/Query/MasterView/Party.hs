-- | 拠点と取引先の一覧（設計書 11.7、FR-MST-002）。
module Query.MasterView.Party
    ( OfficeRow (..)
    , officeView
    , CounterpartyRow (..)
    , counterpartyView
    )
where

import Data.Foldable (toList)
import Data.List (sortOn)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.List.NonEmpty qualified as NonEmpty

import Domain.Master.Counterparty (CounterpartyId, CounterpartyRole, CounterpartyState)
import Domain.Master.Office (OfficeId, OfficeState)

import Domain.Master.Counterparty qualified as Counterparty
import Domain.Master.Office qualified as Office


data OfficeRow = OfficeRow {
    officeRowId :: OfficeId
    , officeRowName :: Text
    , officeOpenedOn :: Day
    , officeClosedOn :: Maybe Day
    , officePrimary :: Bool
    , officeRowPostal :: Maybe Text
    , officeRowAddress :: Text
    -- ^ 所在地の最初の行
    }
    deriving stock (Eq, Show)


officeView :: OfficeState -> [OfficeRow]
officeView =
    map toRow
        . sortOn
            (\o -> (Office.openedOn (Office.officeContent o), Office.officeName (Office.officeContent o)))
        . Office.findAllOffices
    where
        toRow o =
            OfficeRow
                (Office.officeId o)
                (Office.officeName (Office.officeContent o))
                (Office.openedOn (Office.officeContent o))
                (Office.closedOn o)
                (Office.isPrimary o)
                (Office.postalCode (Office.officeAddress (Office.officeContent o)))
                (NonEmpty.head (Office.addressLines (Office.officeAddress (Office.officeContent o))))


data CounterpartyRow = CounterpartyRow {
    counterpartyRowId :: CounterpartyId
    , counterpartyRowName :: Text
    , counterpartyRowKana :: Maybe Text
    , counterpartyRowRegistration :: Maybe Text
    , counterpartyRowPaymentTerms :: Maybe Text
    , counterpartyRowInvoiceCheckedOn :: Maybe Day
    , counterpartyRowRoles :: [CounterpartyRole]
    , counterpartyRowActive :: Bool
    }
    deriving stock (Eq, Show)


counterpartyView :: CounterpartyState -> [CounterpartyRow]
counterpartyView = map toRow . sortOn sortKey . Counterparty.findAllCounterparties
    where
        content = Counterparty.counterpartyContent
        sortKey c = fromMaybe (Counterparty.counterpartyName (content c)) (Counterparty.counterpartyKana (content c))
        toRow c =
            CounterpartyRow
                (Counterparty.counterpartyId c)
                (Counterparty.counterpartyName (content c))
                (Counterparty.counterpartyKana (content c))
                (Counterparty.registrationNumberText <$> Counterparty.counterpartyRegistration (content c))
                (Counterparty.counterpartyPaymentTerms (content c))
                (Counterparty.counterpartyInvoiceCheckedOn (content c))
                (toList (Counterparty.counterpartyRoles (content c)))
                (Counterparty.isActive c)
