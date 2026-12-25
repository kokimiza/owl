{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | 経済的事実の内容・版・知った日（設計書 6.4、6.4.3）。
module Domain.Fact.Content
    ( FactId
    , FactDates (..)
    , FactKind (..)
    , FactContent (..)
    , FactOrigin (..)
    , InitialFactStatus (..)
    , KnownOn (..)
    , KnowledgeInput (..)
    , RevisionKind (..)
    , Revision (..)
    , revisionNumber
    , revisionContent
    , revisionReason
    , revisionKind
    , revisionKnownOn
    )
where

import Data.Data (Data)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Domain.Master.Counterparty (CounterpartyId)
import Domain.Shared.Id
import Domain.Shared.Money (Money)
import Domain.Shared.Reason (Reason)


type FactId = Id 'KFact


data FactDates = FactDates {
    occurredOn :: Day
    , contractedOn :: Maybe Day
    , invoicedOn :: Maybe Day
    , settledOn :: Maybe Day
    , availableOn :: Maybe Day
    }
    deriving stock (Data, Eq, Generic, Show)


data FactKind
    = Sale
    | Purchase
    | Receipt
    | Payment
    | ResourceAcquisition
    | ResourceDisposal
    | Borrowing
    | Repayment
    | Transfer
    | CapitalContribution
    | OwnerContribution
    | OwnerDrawing
    | Return
    | Refund
    | OtherFact Text
    deriving stock (Data, Eq, Generic, Show)


data FactContent = FactContent {
    kind :: FactKind
    , dates :: FactDates
    , description :: Text
    , counterparty :: Maybe CounterpartyId
    , amount :: Money
    , items :: [Text]
    , contract :: Maybe Text
    }
    deriving stock (Data, Eq, Generic, Show)


data FactOrigin = Observed (NonEmpty (Id 'KObservation)) | Manual Reason
    deriving stock (Data, Eq, Generic, Show)


data InitialFactStatus = AsDraft | AsConfirmed
    deriving stock (Data, Eq, Generic, Show)


data KnownOn = Declared Day | DefaultedToRecordedDay Day
    deriving stock (Data, Eq, Generic, Show)


data KnowledgeInput = KnowledgeInput Day (Maybe Day)
    deriving stock (Data, Eq, Generic, Show)


data RevisionKind = CorrectsRecord | AddsInformation
    deriving stock (Data, Eq, Generic, Show)


data Revision = Revision Integer FactContent (Maybe (RevisionKind, Reason)) KnownOn
    deriving stock (Data, Eq, Generic, Show)


revisionNumber :: Revision -> Integer
revisionNumber (Revision n _ _ _) = n


revisionContent :: Revision -> FactContent
revisionContent (Revision _ content _ _) = content


revisionReason :: Revision -> Maybe Reason
revisionReason (Revision _ _ change _) = snd <$> change


revisionKind :: Revision -> Maybe RevisionKind
revisionKind (Revision _ _ change _) = fst <$> change


revisionKnownOn :: Revision -> KnownOn
revisionKnownOn (Revision _ _ _ date) = date
