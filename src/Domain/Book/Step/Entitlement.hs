{- | 記録の全体が、使った権限で足りているか（eyrie の設計書 8.11）。

誰を登録・失効してよいかは "Domain.Authority" が決める。ここでは、イベントの中身を見ないと決まらないことを確かめる。
-}
module Domain.Book.Step.Entitlement (checkEntitlement, checkAuthority) where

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
import Domain.Authority.Carried (Basis (..), Carried (..))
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
    unless (isEachAuthenticated (usedBy at)) (Left Impersonates)
    exact <- first NotInForce (carriesExactly (basis (backing at)) events (carried (backing at)))
    unless exact (Left CarriesOtherChanges)
    -- 権限の層は、失効した端末の記録を除いて初めて断られた登録を、まだ数えていることがある。残っているときだけ、採用された登録だけで確かめ直す
    unless (Map.null (lingering (basis (backing at)))) (checkAuthority at)
    unless (isFounding || all isPersonnel events || uses at Write) (Left (LacksPermission Write))
    for_ events checkManaging
    for_ (Set.toList (usedIn (usedBy at))) \case
        InvitedAs _ i ->
            unless (or [i == spent | ActorEvent (ActorJoined spent _) <- events]) (Left (InvitationNotSpent i))
        SessionOf p _ s -> checkSession p s
        _ -> pure ()
    -- 許しを使ったと記録に残させる。承認を必須にすると許しは失効するので、並行して承認を省いた記録は、権限の層が境界の外に置く
    unless (isFounding || uses at Unattended) $
        for_ (foldMap needingApproval events) \operation ->
            unless (isApproved operation) (Left (NeedsApproval operation))
    where
        -- 最初の記録には、まだ誰も登録されていない。登録も、同じ記録で行う
        isFounding =
            Map.null (enrolled (standingOf at))
                && or [True | MembershipEvent (OrganizationCreated {}) <- events]
        -- 登録や失効を伴わないので、"Domain.Authority" には現れない。使う権限を選ぶときも、ここを見る
        checkManaging = \case
            MembershipEvent (PeerInvited {}) -> managing
            MembershipEvent (PeerInvitationFailed _) -> managing
            -- 登録と同じ重さなので、承認が任意の帳簿でも、Owner の端末と Owner のパスキーを求める
            ActorEvent (ActorJoiningConfirmed {}) -> do
                managing
                when (Set.null (ownersApprovingIn (usedBy at))) (Left (LacksPermission Approve))
            _ -> Right ()
        managing = unless (uses at Manage) (Left (LacksPermission Manage))
        holdsAny permission = any (Set.member permission) (active (standingOf at))
        isApproved operation
            | Person.Member `elem` requiredRoles operation = not (Set.null (approversIn (usedBy at)))
            | otherwise = not (Set.null (ownersApprovingIn (usedBy at)))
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


-- | 記録に付いている操作が、採用された登録だけで許されるか。
checkAuthority :: Ord c => Standpoint c -> Either Refusal ()
checkAuthority at = unless (all isWithinAuthority (carried (backing at))) (Left ChangesBeyondAuthority)
    where
        isWithinAuthority one = case change one of
            Revoking p
                | Map.member p refused -> mayStopLingering refused (standingOf at) (usedBy at) p
            asked -> mayChange (standingOf at) (usedBy at) asked
        refused = lingering (basis (backing at))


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
