{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | 経済的事実の間の関係（設計書 6.4.4）。
module Domain.Fact.Link
    ( FactRelationKind (..)
    , FactLinkStatus (..)
    , FactLink (..)
    , factLinkId
    , factLinkFrom
    , factLinkTo
    , factLinkKind
    , factLinkAmount
    , factLinkStatus
    , reaches
    )
where

import Data.Data (Data)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Fact.Content
import Domain.Shared.Id
import Domain.Shared.Money (Money)
import Domain.Shared.Reason (Reason)


data FactRelationKind = Settles | Returns | Refunds | RelatedTo | Modifies
    deriving stock (Data, Eq, Generic, Show)


data FactLinkStatus = FactLinkActive | FactLinkRevokedStatus Reason
    deriving stock (Data, Eq, Generic, Show)


data FactLink = FactLink (Id 'KLink) FactId FactId FactRelationKind (Maybe Money) FactLinkStatus
    deriving stock (Data, Eq, Generic, Show)


factLinkId :: FactLink -> Id 'KLink
factLinkId (FactLink i _ _ _ _ _) = i


factLinkFrom :: FactLink -> FactId
factLinkFrom (FactLink _ from _ _ _ _) = from


factLinkTo :: FactLink -> FactId
factLinkTo (FactLink _ _ to _ _ _) = to


factLinkKind :: FactLink -> FactRelationKind
factLinkKind (FactLink _ _ _ relation _ _) = relation


factLinkAmount :: FactLink -> Maybe Money
factLinkAmount (FactLink _ _ _ _ value _) = value


factLinkStatus :: FactLink -> FactLinkStatus
factLinkStatus (FactLink _ _ _ _ _ status) = status


reaches :: FactRelationKind -> FactId -> FactId -> [FactLink] -> Bool
reaches relation start target links = visit Set.empty [start]
    where
        successors =
            Map.fromListWith
                (<>)
                [(factLinkFrom link, [factLinkTo link]) | link <- links, factLinkKind link == relation]
        visit _ [] = False
        visit seen (i : rest)
            | i == target = True
            | Set.member i seen = visit seen rest
            | otherwise = visit (Set.insert i seen) (Map.findWithDefault [] i successors <> rest)
