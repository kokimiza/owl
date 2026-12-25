-- | 利用者・パスキー・招待・セッション（集約の子）。役割と停止は Epoch の履歴として持つ。
module Domain.Actor.Registry.Entity
    ( ActorRole (..)
    , ApprovalPolicy (..)
    , InvitationTarget (..)
    , NewCredential (..)
    , Revocation (..)
    , SessionTerms (..)
    , SessionStart (..)
    , Actor (..)
    , ActorCredential (..)
    , ActorInvitation (..)
    , ActorSession (..)
    , findCredentials
    , roleAt
    , isActorActiveAt
    , isCredentialActiveAt
    , activeCredentialsAt
    )
where

import Data.Data (Data)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Actor.Registry.Key
import Domain.Shared.Digest (Digest, HashPurpose (..))
import Domain.Shared.Epoch (Epoch)
import Domain.Shared.Reason (Reason)


data ActorRole = Owner | Member
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


data ApprovalPolicy = ApprovalOptional | ApprovalRequired
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


data InvitationTarget
    = -- | 新しい利用者として参加する（表示名と役割は招待した Owner が決める）
      NewActor Text ActorRole
    | -- | 既存の利用者がパスキーを足す
      ExistingActor ActorId
    deriving stock (Data, Eq, Generic, Show)


data NewCredential = NewCredential {
    newCredentialId :: CredentialId
    , newCredentialKey :: PasskeyPublicKey
    , newCredentialLabel :: Text
    }
    deriving stock (Data, Eq, Generic, Show)


data Revocation
    = RevokedFor Reason
    | -- | 復旧（RecoverOwner）による初期化（AU7）
      ResetByRecovery
    deriving stock (Data, Eq, Generic, Show)


-- | サインインで始まるセッションの条件。'sessionDigest' の対象（証拠を含まない）。
data SessionTerms = SessionTerms {
    termsSession :: SessionId
    , termsActor :: ActorId
    , termsBook :: BookId
    , termsPeer :: PeerId
    , termsStartedAt :: UTCTime
    , termsExpiresAt :: UTCTime
    , termsEpoch :: Epoch
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 'ActorSignedIn' が記録する、セッションの条件とパスキーの証拠。
data SessionStart = SessionStart {
    sessionTerms :: SessionTerms
    , sessionEvidence :: PasskeyEvidence
    }
    deriving stock (Data, Eq, Generic, Show)


-- 集約 ------------------------------------------------------------------------

data Actor = Actor {
    actorId :: ActorId
    , actorName :: Text
    , roles :: Map Epoch ActorRole
    , credentials :: Map CredentialId ActorCredential
    , actorRegisteredAt :: Epoch
    , actorRetirement :: Maybe (Epoch, Reason)
    }
    deriving stock (Data, Eq, Generic, Show)


data ActorCredential = ActorCredential {
    credentialId :: CredentialId
    , credentialKey :: PasskeyPublicKey
    , credentialLabel :: Text
    , credentialAddedAt :: Epoch
    , credentialRevocation :: Maybe (Epoch, Revocation)
    }
    deriving stock (Data, Eq, Generic, Show)


data ActorInvitation = ActorInvitation {
    invitationTarget :: InvitationTarget
    , invitationSecretHash :: Digest 'InvitationPurpose
    , invitationExpiresAt :: UTCTime
    , isInvitationConsumed :: Bool
    }
    deriving stock (Data, Eq, Generic, Show)


data ActorSession = ActorSession {
    sessionStart :: SessionStart
    , isSessionEnded :: Bool
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 利用者のすべてのパスキー（停止したものを含む）。
findCredentials :: Actor -> [ActorCredential]
findCredentials = Map.elems . credentials


-- | その Epoch での役割。まだ登録されていなければ 'Nothing'。
roleAt :: Epoch -> Actor -> Maybe ActorRole
roleAt e = fmap snd . Map.lookupLE e . roles


isActorActiveAt :: Epoch -> Actor -> Bool
isActorActiveAt e a = actorRegisteredAt a <= e && maybe True ((> e) . fst) (actorRetirement a)


isCredentialActiveAt :: Epoch -> ActorCredential -> Bool
isCredentialActiveAt e c = credentialAddedAt c <= e && maybe True ((> e) . fst) (credentialRevocation c)


-- | その Epoch で、有効な利用者の有効なパスキー。
activeCredentialsAt :: Epoch -> Actor -> [ActorCredential]
activeCredentialsAt e a
    | isActorActiveAt e a = filter (isCredentialActiveAt e) (Map.elems (credentials a))
    | otherwise = []
