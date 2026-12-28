{- | 利用者の登録簿（設計書 6.25.1、FR-ACT-*）。

組織ごとの集約 'ActorRegistry' と、その子（利用者・パスキー・招待・セッション）。
構成子は公開せず、状態は 'applyEvent' でだけ変わる。変更は Tx の Epoch の次の Epoch から効き、
権限の判定は Tx の Epoch の構成で行う（AU4：停止の前の Epoch で作られた Tx は受け入れる）。

パスキーの暗号の検証はここでは行わない。公開鍵・credential ID・証拠のバイト列は、意味を解釈しない値として持つ。
-}
module Domain.Actor.Registry
    ( -- * 識別子と値
      OrganizationId
    , PeerId
    , ActorId
    , SessionId
    , InvitationId
    , CredentialId
    , mkCredentialId
    , credentialIdBytes
    , PasskeyPublicKey
    , mkPasskeyPublicKey
    , passkeyPublicKeyBytes
    , PasskeyEvidence (..)
    , InvitationKey
    , mkInvitationKey
    , invitationKeyBytes
    , JoiningSignature
    , mkJoiningSignature
    , joiningSignatureBytes
    , ActorRole (..)
    , ApprovalPolicy (..)
    , NewCredential (..)
    , Revocation (..)
    , SessionTerms (..)
    , SessionStart (..)
    , BookId

      -- * 失敗
    , ActorError (..)
    , ApprovalFlaw (..)
    , SessionFlaw (..)
    , InvitationFlaw (..)

      -- * 集約
    , ActorRegistry
    , emptyRegistry
    , registryOrganization
    , Actor
    , actorId
    , actorName
    , actorRegisteredAt
    , actorRetirement
    , ActorCredential
    , credentialId
    , credentialKey
    , credentialLabel
    , credentialAddedAt
    , credentialRevocation
    , ActorInvitation
    , InvitationStatus (..)
    , invitationFor
    , invitationKey
    , invitationExpiresAt
    , invitationStatus
    , ActorSession
    , sessionStart
    , isSessionEnded

      -- * 照会（状態の中の検索）
    , findActor
    , findAllActors
    , findCredentials
    , findCredentialOwner
    , findInvitation
    , findAllInvitations
    , findSession
    , policyAt
    , roleAt
    , isActorActiveAt
    , isCredentialActiveAt
    , activeCredentialsAt
    , hasCredentialedOwnerAt

      -- * イベント
    , ActorEvent (..)
    , changesConfiguration
    , applyEvent
    )
where

import Domain.Actor.Registry.Entity
import Domain.Actor.Registry.Error
import Domain.Actor.Registry.Key
import Domain.Actor.Registry.State

