{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | 事実の間の関係の判断。決済と変更は循環させない（設計書 6.5.2）。
module Domain.Fact.LinkService
    ( linkFacts
    , revokeFactLink
    )
where

import Data.Foldable (find)

import Data.Map.Strict qualified as Map

import Domain.Fact.Content
import Domain.Fact.Entity
import Domain.Fact.Error
import Domain.Fact.FactService
import Domain.Fact.Link
import Domain.Fact.State
import Domain.Shared.Id
import Domain.Shared.Money (Money)
import Domain.Shared.Occasion
import Domain.Shared.Reason (Reason)
import Domain.Shared.Validation


linkFacts
    :: Occasion
    -> FactState
    -> Id 'KLink
    -> FactId
    -> FactId
    -> FactRelationKind
    -> Maybe Money
    -> Validation [FactError] FactEvent
linkFacts occasion state i from to relation value =
    FactsLinked (FactLink i from to relation value FactLinkActive)
        <$ ( check (Map.notMember i (factLinks state)) (DuplicateFactLinkId i)
                *> check (from /= to) (SelfFactLink from)
                *> linkable from
                *> linkable to
                *> maybe (ok ()) (failure . (: []) . DuplicateFactRelation . factLinkId) (find sameRelation active)
                *> case relation of
                    Settles -> rejectCycle CyclicSettlement
                    Modifies -> rejectCycle CyclicModification
                    _ -> ok ()
           )
    where
        rejectCycle err = check (from == to || not (reaches relation to from active)) (err from to)
        -- 書いた人の知らないうちに取り消された事実でも、受け取った関係は断らない
        linkable fact
            | occasion == Receiving, Just True <- isRetracted <$> findFact fact state = ok ()
            | otherwise = () <$ validateFactStatus state Confirmed FactNotConfirmed fact
        active = activeFactLinks state
        sameRelation link =
            factLinkKind link == relation
                && ( (factLinkFrom link == from && factLinkTo link == to)
                        || (relation == RelatedTo && factLinkFrom link == to && factLinkTo link == from)
                   )


revokeFactLink :: FactState -> Id 'KLink -> Reason -> Validation [FactError] FactEvent
revokeFactLink state i reason = case findFactLink i state of
    Nothing -> failure [FactLinkNotFound i]
    Just link ->
        FactLinkRevoked i reason <$ check (factLinkStatus link == FactLinkActive) (FactLinkAlreadyRevoked i)
