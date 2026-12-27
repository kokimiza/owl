{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | 事実の記録・訂正の判断（設計書 6.5、MS4・J13）。
module Domain.Fact.FactService
    ( knownOn
    , FactContext (..)
    , validateNewCounterparty
    , recordFact
    , validateFactStatus
    , reviseFact
    )
where

import Data.Foldable (traverse_)
import Data.List.NonEmpty (NonEmpty (..))

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Fact.Content
import Domain.Fact.Entity
import Domain.Fact.Error
import Domain.Fact.State
import Domain.Master.Counterparty (CounterpartyState, findCounterpartyProblemOn)
import Domain.Shared.Id
import Domain.Shared.Occasion
import Domain.Shared.Reason (Reason)
import Domain.Shared.Validation


knownOn :: KnowledgeInput -> Validation [FactError] KnownOn
knownOn (KnowledgeInput recorded Nothing) = ok (DefaultedToRecordedDay recorded)
knownOn (KnowledgeInput recorded (Just declared)) =
    Declared declared <$ check (declared <= recorded) (FutureKnownOn declared recorded)


data FactContext = FactContext {
    observationExists :: Id 'KObservation -> Bool
    , factCounterparties :: CounterpartyState
    -- ^ 事実の取引先の参照先（MS4）
    , factOccasion :: Occasion
    }


{- | 直前の内容と違う取引先だけを新しい参照として検証する（MS4・J13）。訂正・編集が元の参照を
引き継ぐときは、その後に無効化された取引先でも受け入れる。
-}
validateNewCounterparty
    :: FactContext -> FactState -> FactId -> FactContent -> Validation [FactError] ()
validateNewCounterparty ctx state i content = case counterparty content of
    Just c
        | Just c /= previous
        , Just problem <- findCounterpartyProblemOn (factOccasion ctx) c (factCounterparties ctx) ->
            failure [FactCounterpartyUnavailable c problem]
    _ -> ok ()
    where
        previous = counterparty . revisionContent . currentRevision =<< findFact i state


recordFact
    :: FactContext
    -> FactState
    -> FactId
    -> InitialFactStatus
    -> FactOrigin
    -> FactContent
    -> Validation [FactError] (KnownOn -> FactEvent)
recordFact ctx state i initial origin content =
    (\date -> FactRecorded (BusinessEvent i origin status (Revision 1 content Nothing date :| [])))
        <$ (check unused (DuplicateFactId i) *> validateOrigin)
    where
        unused = Map.notMember i (facts state) && Set.notMember i (discardedFacts state)
        status = case initial of AsDraft -> Draft; AsConfirmed -> Confirmed
        validateOrigin = case origin of
            Manual _ -> ok ()
            Observed observations -> traverse_ (\obs -> check (observationExists ctx obs) (ObservationNotFound obs)) observations


validateFactStatus
    :: FactState -> FactStatus -> (FactId -> FactError) -> FactId -> Validation [FactError] BusinessEvent
validateFactStatus state required invalid i = case findFact i state of
    Nothing -> failure [FactNotFound i]
    Just fact -> fact <$ check (factStatus fact == required) (invalid i)


reviseFact :: RevisionKind -> FactContent -> Reason -> BusinessEvent -> KnownOn -> FactEvent
reviseFact change content reason fact date =
    FactRevised
        (factId fact)
        (Revision (revisionNumber (currentRevision fact) + 1) content (Just (change, reason)) date)
