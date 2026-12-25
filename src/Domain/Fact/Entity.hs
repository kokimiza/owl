{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | 経済的事実と、自分の状態だけで決まる性質（設計書 6.4）。
module Domain.Fact.Entity
    ( FactStatus (..)
    , BusinessEvent (..)
    , factId
    , factDate
    , factOrigin
    , factStatus
    , isRetracted
    , factRevisions
    , currentRevision
    )
where

import Data.Data (Data)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.List.NonEmpty qualified as NE

import Domain.Fact.Content
import Domain.Shared.Reason (Reason)


data FactStatus = Draft | Confirmed | Retracted Reason KnownOn
    deriving stock (Data, Eq, Generic, Show)


data BusinessEvent = BusinessEvent {
    factKey :: FactId
    , recordedOrigin :: FactOrigin
    , recordedStatus :: FactStatus
    , revisions :: NonEmpty Revision
    }
    deriving stock (Data, Eq, Generic, Show)


factId :: BusinessEvent -> FactId
factId = (.factKey)


-- | 事実の起きた日（最新の版）。
factDate :: BusinessEvent -> Day
factDate = occurredOn . dates . revisionContent . currentRevision


factOrigin :: BusinessEvent -> FactOrigin
factOrigin = (.recordedOrigin)


factStatus :: BusinessEvent -> FactStatus
factStatus = (.recordedStatus)


-- | 取り下げた事実か。
isRetracted :: BusinessEvent -> Bool
isRetracted fact = case factStatus fact of
    Retracted _ _ -> True
    _ -> False


factRevisions :: BusinessEvent -> NonEmpty Revision
factRevisions = (.revisions)


currentRevision :: BusinessEvent -> Revision
currentRevision = NE.head . factRevisions
