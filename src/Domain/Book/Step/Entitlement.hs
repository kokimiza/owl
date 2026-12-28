{- | 記録の全体が、使った権限で足りているか（eyrie の設計書 8.11）。

誰を登録・失効してよいかは "Domain.Authority" が決める。ここでは、イベントの中身を見ないと決まらないことを確かめる。
-}
module Domain.Book.Step.Entitlement (checkEntitlement) where

import Control.Monad (unless, when)
import Data.Bifunctor (first)
import Data.Foldable (for_)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Actor.Approval (Operation (..), requiredRoles)
import Domain.Actor.Registry
    ( ActorError (..)
    , ActorEvent (..)
    , ActorId
    , PasskeyEvidence (..)
    , SessionFlaw (..)
    , SessionId
    , SessionStart (..)
    , SessionTerms (..)
    )
import Domain.Authority
import Domain.Authority.Recorded (carriesExactly)
import Domain.Book (BookError (..))
import Domain.Book.Authorization (operationsOf)
import Domain.Book.Step.Directory
import Domain.Book.Step.Refusal
import Domain.Book.Step.Standpoint
import Domain.Event (DomainEvent (..))
import Domain.Membership (MembershipEvent (..))

import Domain.Actor.Registry qualified as Person


checkEntitlement :: Ord c => Standpoint c -> [DomainEvent] -> Directory c -> Either Refusal ()
checkEntitlement at events directory = do
    unless (isEachAuthenticated (used behind)) (Left Impersonates)
    exact <- first NotInForce (carriesExactly (standing behind) (used behind) events (carried behind))
    unless exact (Left CarriesOtherChanges)
    unless (isFounding || all isPersonnel events || uses at Write) (Left (LacksPermission Write))
    for_ (Set.toList (usedIn (used behind))) \case
        InvitedAs _ i ->
            unless (or [i == spent | ActorEvent (ActorJoined spent _) <- events]) (Left (InvitationNotSpent i))
        SessionOf p _ s -> checkSession p s
        _ -> pure ()
    unless (isFounding || holdsAny Unattended) $
        for_ (foldMap needingApproval events) \operation ->
            unless (isApproved operation) (Left (NeedsApproval operation))
    where
        behind = backing at
        -- 最初の記録には、まだ誰も登録されていない。登録も、同じ記録で行う
        isFounding =
            Map.null (enrolled (standing behind))
                && or [True | MembershipEvent (OrganizationCreated {}) <- events]
        holdsAny permission = any (Set.member permission) (active (standing behind))
        isApproved operation
            | Person.Member `elem` requiredRoles operation = not (Set.null (approversIn (used behind)))
            | otherwise = not (Set.null (ownersApprovingIn (used behind)))
        -- サインインの期限と、始めたパスキーの停止は、権限の状態だけからは分からない
        checkSession :: ActorId -> SessionId -> Either Refusal ()
        checkSession p s =
            case [start | ActorEvent (ActorSignedIn start) <- knownOn at (SessionPage s) directory] of
                [] -> refuse SessionUnknown
                starts -> for_ starts \start -> do
                    let
                        terms = sessionTerms start
                        begunWith = evidenceCredential (sessionEvidence start)
                    when
                        (writtenAt at < termsStartedAt terms || writtenAt at >= termsExpiresAt terms)
                        (refuse SessionOutsidePeriod)
                    unless
                        (holdsAny (PasskeyOf p begunWith))
                        (Left (NotAllowed [BookActorError (RevokedCredential begunWith)]))
        refuse flaw = Left (NotAllowed [BookActorError (SessionInvalid flaw)])


isPersonnel :: DomainEvent -> Bool
isPersonnel = \case
    MembershipEvent _ -> True
    ActorEvent _ -> True
    _ -> False


-- | 承認の要る操作。端末の招待のほかの、端末と利用者の変更は、"Domain.Authority" が決める。
needingApproval :: DomainEvent -> [Operation]
needingApproval event = case event of
    MembershipEvent (PeerInvited {}) -> operationsOf event
    _ | isPersonnel event -> []
    _ -> operationsOf event
