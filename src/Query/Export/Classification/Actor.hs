-- | 主体・エージェント・端末の参加の、型と欄の扱い。
module Query.Export.Classification.Actor
    ( actorFields
    )
where

import Query.Export.Classification.Field


actorFields :: [TypeFields]
actorFields =
    [ shown "Domain.Actor.Approval.ActorClaim" ["Approved", "Declared", "Registered", "SignedIn"]
    , shown
        "Domain.Actor.Registry.Entity.Actor"
        [ "actorId"
        , "actorName"
        , "actorRegisteredAt"
        , "actorRetirement"
        , "credentials"
        , "roles"
        ]
    , partly
        "Domain.Actor.Registry.Entity.ActorCredential"
        [ "credentialAddedAt"
        , "credentialId"
        , "credentialLabel"
        , "credentialRevocation"
        ]
        [ "credentialKey"
        ]
    , shown
        "Domain.Actor.Registry.Entity.ActorInvitation"
        ["invitationExpiresAt", "invitationFor", "invitationKey", "invitationStatus"]
    , shown
        "Domain.Actor.Registry.State.ActorRegistry"
        [ "actors"
        , "credentialOwners"
        , "invitations"
        , "organization"
        , "policies"
        , "sessions"
        ]
    , shown "Domain.Actor.Registry.Entity.ActorRole" ["Member", "Owner"]
    , shown "Domain.Actor.Registry.Entity.ActorSession" ["isSessionEnded", "sessionStart"]
    , shown "Domain.Actor.Registry.Entity.ApprovalPolicy" ["ApprovalOptional", "ApprovalRequired"]
    , shown "Domain.Actor.Registry.Key.CredentialId" ["CredentialId"]
    , shown
        "Domain.Actor.Registry.Entity.InvitationStatus"
        ["InvitationOpen", "InvitationUsed", "InvitationWithdrawnFor"]
    , partly
        "Domain.Actor.Registry.Key.PasskeyEvidence"
        [
        ]
        [ "evidenceAuthenticatorData"
        , "evidenceClientData"
        , "evidenceCredential"
        , "evidenceSignature"
        ]
    , shown "Domain.Actor.Registry.Key.InvitationKey" ["InvitationKey"]
    , shown "Domain.Actor.Registry.Key.PasskeyPublicKey" ["PasskeyPublicKey"]
    , shown "Domain.Actor.Registry.Entity.Revocation" ["ResetByRecovery", "RevokedFor"]
    , partly "Domain.Actor.Registry.Entity.SessionStart" ["sessionTerms"] ["sessionEvidence"]
    , shown
        "Domain.Actor.Registry.Entity.SessionTerms"
        [ "termsActor"
        , "termsBook"
        , "termsEpoch"
        , "termsExpiresAt"
        , "termsPeer"
        , "termsSession"
        , "termsStartedAt"
        ]
    , shown "Domain.AgentActor.AgentActor" ["agentActorId", "agentActorInput", "agentActorStateKind"]
    , shown
        "Domain.AgentActor.AgentDraft"
        [ "draftAgent"
        , "draftIdOf"
        , "draftOn"
        , "draftPermission"
        , "draftStatus"
        , "draftSummary"
        ]
    , shown
        "Domain.AgentActor.AgentInput"
        [ "agentName"
        , "agentResponsible"
        , "agentScope"
        , "agentValidTo"
        ]
    , shown
        "Domain.AgentActor.AgentPermission"
        [ "DraftFact"
        , "DraftJournal"
        , "ProposeDecision"
        , "ReadOnly"
        ]
    , shown "Domain.AgentActor.AgentState" ["agents", "drafts"]
    , shown "Domain.AgentActor.AgentStateKind" ["AgentActive", "AgentRevoked", "AgentSuspended"]
    , shown "Domain.AgentActor.DraftStatus" ["DraftApproved", "DraftPending", "DraftRejected"]
    , partly
        "Domain.Membership.State.Invite"
        [ "inviteExpiresAt"
        , "inviteIdOf"
        , "inviteInviter"
        , "inviteOutcome"
        ]
        [ "inviteSecretHash"
        ]
    , shown
        "Domain.Membership.State.InviteOutcome"
        [ "InviteInvalidated"
        , "InvitePending"
        , "InviteUsed"
        ]
    , shown
        "Domain.Membership.Member.Member"
        [ "memberExchangeKey"
        , "memberGrantedAt"
        , "memberPeer"
        , "memberRevokedAt"
        , "memberRoles"
        , "memberSigningKey"
        ]
    , shown "Domain.Membership.Key.MemberExchangeKey" ["MemberExchangeKey"]
    , shown "Domain.Membership.Member.MemberRole" ["Bookkeeper", "Owner", "Viewer"]
    , shown "Domain.Membership.Key.MemberSigningKey" ["MemberSigningKey"]
    , shown "Domain.Membership.State.MembershipState" ["membershipOrg"]
    , shown
        "Domain.Membership.State.Organization"
        [ "organizationDataKeyVersion"
        , "organizationEpoch"
        , "organizationId"
        , "organizationInvites"
        , "organizationMembers"
        , "organizationRoot"
        ]
    , shown "Domain.Membership.Key.OrganizationRootKey" ["OrganizationRootKey"]
    , shown
        "Domain.Membership.Member.Revocation"
        [ "RevocationUnrecorded"
        , "RevokedByRecovery"
        , "RevokedFor"
        ]
    ]
