-- | 本人確認の失敗と、その細かい理由。
module Domain.Actor.Registry.Error
    ( ApprovalFlaw (..)
    , SessionFlaw (..)
    , InvitationFlaw (..)
    , ActorError (..)
    )
where

import Data.Data (Data)
import GHC.Generics (Generic)

import Domain.Actor.Registry.Key


-- 失敗（付録 D の E-ACT）-------------------------------------------------------

data ApprovalFlaw
    = -- | 別の組織の RP ID で作られた
      OtherOrganization
    | -- | チャレンジが、この記録のものではない（AU3）
      OtherChallenge
    | -- | 利用者の確認（UV）がない
      UserNotVerified
    | -- | 署名を検証した公開鍵が、登録した公開鍵と違う
      KeyMismatch
    | -- | 別の Epoch で検証した承認
      OtherEpoch
    | -- | 主体と違う利用者の承認
      OtherActor
    | -- | 署名・client data・RP ID の検証に失敗した
      SignatureInvalid
    deriving stock (Data, Eq, Generic, Show)


data SessionFlaw
    = SessionUnknown
    | SessionOtherActor
    | SessionOtherPeer
    | SessionEnded
    | SessionOutsidePeriod
    | -- | 期限が開始の前か、開始から 12 時間を超える
      SessionPeriodInvalid
    | -- | セッションの条件（端末・帳簿・Epoch・開始）が、記録する Tx と合わない
      SessionTermsMismatch
    deriving stock (Data, Eq, Generic, Show)


data InvitationFlaw
    = InvitationUnknown
    | InvitationConsumed
    | InvitationWithdrawn
    | InvitationExpired
    | -- | 招待の鍵で署名していない
      SecretMismatch
    | -- | 参加する側が、招待された利用者を変えた
      TargetMismatch
    | -- | 期限が発行の前か、発行から 24 時間を超える
      InvitationPeriodInvalid
    deriving stock (Data, Eq, Generic, Show)


data ActorError
    = -- | E-ACT-001（AU5）
      ApprovalMissing
    | -- | E-ACT-003（AU3）
      ApprovalInvalid ApprovalFlaw
    | -- | E-ACT-004（AU4）
      UnknownActor ActorId
    | RetiredActor ActorId
    | -- | E-ACT-005（AU4）
      UnknownCredential CredentialId
    | RevokedCredential CredentialId
    | -- | E-ACT-006（AU5）
      ApproverNotPermitted ActorId
    | -- | E-ACT-007（AU1, AU2）
      LastOwnerCredential
    | -- | E-ACT-008（AU8）
      AlreadyRetired ActorId
    | AlreadyRevoked CredentialId
    | -- | E-ACT-009（AU10）
      SessionInvalid SessionFlaw
    | -- | E-ACT-010（AU9）
      InvitationInvalid InvitationFlaw
    | -- | E-ACT-011（AU12）
      CredentialProofInvalid CredentialId
    | -- | E-ACT-012（AU13）
      CredentialAdditionNotAuthorized ActorId
    | -- | E-ACT-013（AU7）
      RecoveryNotAuthorized
    | -- | E-ACT-014
      ActorAlreadyRegistered ActorId
    | CredentialAlreadyRegistered CredentialId
    | SessionAlreadyStarted SessionId
    | InvitationAlreadyIssued InvitationId
    | -- | E-ACT-015
      EmptyActorName
    | EmptyCredentialLabel
    deriving stock (Data, Eq, Generic, Show)
