{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | 経済的事実の判断の失敗（設計書 6.5）。
module Domain.Fact.Error
    ( FactError (..)
    )
where

import Data.Data (Data)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Domain.Fact.Content
import Domain.Master.Counterparty (CounterpartyId, CounterpartyProblem)
import Domain.Shared.Id


data FactError
    = DuplicateFactId FactId
    | FactNotFound FactId
    | FactNotDraft FactId
    | FactNotConfirmed FactId
    | ObservationNotFound (Id 'KObservation)
    | FutureKnownOn Day Day
    | DuplicateFactLinkId (Id 'KLink)
    | FactLinkNotFound (Id 'KLink)
    | FactLinkAlreadyRevoked (Id 'KLink)
    | SelfFactLink FactId
    | DuplicateFactRelation (Id 'KLink)
    | CyclicModification FactId FactId
    | CyclicSettlement FactId FactId
    | -- | 新しく参照する取引先が使えない（MS4・J13）。
      FactCounterpartyUnavailable CounterpartyId CounterpartyProblem
    deriving stock (Data, Eq, Generic, Show)
