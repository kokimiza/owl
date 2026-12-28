-- | 登録簿の状態・イベントと、その中の検索。
module Domain.Actor.Registry.State
    ( ActorRegistry (..)
    , registryOrganization
    , emptyRegistry
    , findActor
    , findAllActors
    , findCredentialOwner
    , findInvitation
    , findAllInvitations
    , findSession
    , policyAt
    , hasCredentialedOwnerAt
    , ActorEvent (..)
    , changesConfiguration
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Map.Strict (Map)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Actor.Registry.Entity
import Domain.Actor.Registry.Key
import Domain.Shared.Epoch (Epoch, genesisEpoch, nextEpoch)
import Domain.Shared.Reason (Reason)


data ActorRegistry = ActorRegistry {
    organization :: OrganizationId
    , policies :: Map Epoch ApprovalPolicy
    , actors :: Map ActorId Actor
    , credentialOwners :: Map CredentialId ActorId
    , invitations :: Map InvitationId ActorInvitation
    , sessions :: Map SessionId ActorSession
    }
    deriving stock (Data, Eq, Generic, Show)


registryOrganization :: ActorRegistry -> OrganizationId
registryOrganization = organization


-- | 組織を作った時点の登録簿。利用者はおらず、方針は 'ApprovalOptional'。
emptyRegistry :: OrganizationId -> ActorRegistry
emptyRegistry org =
    ActorRegistry
        org
        (Map.singleton genesisEpoch ApprovalOptional)
        Map.empty
        Map.empty
        Map.empty
        Map.empty


-- 照会 ------------------------------------------------------------------------

findActor :: ActorId -> ActorRegistry -> Maybe Actor
findActor a = Map.lookup a . actors


findAllActors :: ActorRegistry -> [Actor]
findAllActors = Map.elems . actors


findCredentialOwner :: CredentialId -> ActorRegistry -> Maybe (Actor, ActorCredential)
findCredentialOwner c reg = do
    owner <- Map.lookup c (credentialOwners reg) >>= (`findActor` reg)
    cred <- Map.lookup c (credentials owner)
    pure (owner, cred)


findInvitation :: InvitationId -> ActorRegistry -> Maybe ActorInvitation
findInvitation i = Map.lookup i . invitations


findAllInvitations :: ActorRegistry -> [(InvitationId, ActorInvitation)]
findAllInvitations = Map.toList . invitations


findSession :: SessionId -> ActorRegistry -> Maybe ActorSession
findSession s = Map.lookup s . sessions


-- | その Epoch で効いている方針。
policyAt :: Epoch -> ActorRegistry -> ApprovalPolicy
policyAt e = maybe ApprovalOptional snd . Map.lookupLE e . policies


-- | その Epoch で、パスキーを持つ有効な Owner がいる（AU1・AU2）。
hasCredentialedOwnerAt :: Epoch -> ActorRegistry -> Bool
hasCredentialedOwnerAt e = any credentialedOwner . actors
    where
        credentialedOwner a = roleAt e a == Just Owner && not (null (activeCredentialsAt e a))


-- イベント --------------------------------------------------------------------

data ActorEvent
    = ActorRegistered ActorId Text ActorRole
    | ActorRoleChanged ActorId ActorRole
    | ActorRetired ActorId Reason
    | CredentialAdded ActorId NewCredential
    | CredentialRevoked ActorId CredentialId Reason
    | ApprovalPolicyChanged ApprovalPolicy
    | ActorCredentialsReset ActorId [CredentialId]
    | ActorInvited InvitationId ActorId InvitationKey UTCTime
    | ActorInvitationWithdrawn InvitationId Reason
    | ActorJoined InvitationId JoiningSignature
    | -- | 招待で足されたパスキーが本人のものだと、Owner が確かめた。同じ招待が並行して二度使われ、どちらも除外されたときに書く
      ActorJoiningConfirmed InvitationId CredentialId Reason
    | ActorSignedIn SessionStart
    | ActorSignedOut SessionId
    deriving stock (Data, Eq, Generic, Show)


-- | 利用者の構成（権限の判定の材料）を変えるイベントか。サインイン・サインアウトは変えない（設計書 6.25.3）。
changesConfiguration :: ActorEvent -> Bool
changesConfiguration = \case
    ActorSignedIn _ -> False
    ActorSignedOut _ -> False
    ActorJoiningConfirmed {} -> False
    _ -> True


{- | 検証済みのイベントを反映する（全域関数）。引数の Epoch はイベントを含む Tx の Epoch で、
変更は次の Epoch から効く。
-}
applyEvent :: Epoch -> ActorEvent -> ActorRegistry -> ActorRegistry
applyEvent txEpoch event reg = case event of
    ActorRegistered a name role ->
        reg {
            actors =
                Map.insert a (Actor a name (Map.singleton effective role) Map.empty effective Nothing) (actors reg)
            }
    ActorRoleChanged a role ->
        onActor a (\x -> x {roles = Map.insert effective role (roles x)})
    ActorRetired a why ->
        onActor a (\x -> x {actorRetirement = Just (effective, why)})
    CredentialAdded a new ->
        let
            cred =
                ActorCredential
                    (newCredentialId new)
                    (newCredentialKey new)
                    (newCredentialLabel new)
                    effective
                    Nothing
        in
            (onActor a (\x -> x {credentials = Map.insert (newCredentialId new) cred (credentials x)})) {
                credentialOwners = Map.insert (newCredentialId new) a (credentialOwners reg)
                }
    CredentialRevoked a c why ->
        onActor a (revoke (RevokedFor why) [c])
    ApprovalPolicyChanged p ->
        reg {policies = Map.insert effective p (policies reg)}
    ActorCredentialsReset a cs ->
        onActor a (revoke ResetByRecovery cs)
    ActorInvited i invited key expires ->
        reg {
            invitations = Map.insert i (ActorInvitation invited key expires InvitationOpen) (invitations reg)
            }
    ActorInvitationWithdrawn i why -> ending i (InvitationWithdrawnFor why)
    ActorJoined i _ -> ending i InvitationUsed
    ActorJoiningConfirmed {} -> reg
    ActorSignedIn start ->
        reg {
            sessions = Map.insert (termsSession (sessionTerms start)) (ActorSession start False) (sessions reg)
            }
    ActorSignedOut s ->
        reg {sessions = Map.adjust (\x -> x {isSessionEnded = True}) s (sessions reg)}
    where
        effective = nextEpoch txEpoch
        onActor a f = reg {actors = Map.adjust f a (actors reg)}
        ending i status = reg {invitations = Map.adjust (\x -> x {invitationStatus = status}) i (invitations reg)}
        revoke how cs x = x {credentials = foldr (Map.adjust (stop how)) (credentials x) cs}
        stop how c
            | isNothing (credentialRevocation c) = c {credentialRevocation = Just (effective, how)}
            | otherwise = c
