-- | 端末の招待・追加・失効・鍵の更新・復旧の Tx。
module Support.History.Membership
    ( membershipSteps
    , memberKey
    , memberExchange
    )
where

import Crypto.Error (CryptoFailable (..))
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), secondsToDiffTime)
import Data.Word (Word8)

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.UUID.Types qualified as UUID
import Steady.Ed25519 qualified as Ed
import Steady.X25519 qualified as X25519

import Application.Command.History.AttachLabel (attachLabel)
import Application.Command.Membership.AddPeer (addPeer)
import Application.Command.Membership.InvitePeer (invitePeer)
import Application.Command.Membership.RecordDataKeyRotation (recordDataKeyRotation)
import Application.Command.Membership.RecordInvitationFailure (recordInvitationFailure)
import Application.Command.Membership.RecoverOwner (recoverOwner)
import Application.Command.Membership.RevokePeer (revokePeer)
import Application.Port.History.AttachLabel (AttachLabelRequest (..))
import Application.Port.Membership.AddPeer (AddPeerRequest (..))
import Application.Port.Membership.ChangePeerRole (ChangePeerRoleRequest (..))
import Application.Port.Membership.InvitePeer (InvitePeerRequest (..), InvitePeerResponse (..))
import Application.Port.Membership.RecordDataKeyRotation (RecordDataKeyRotationRequest (..))
import Application.Port.Membership.RecordInvitationFailure (RecordInvitationFailureRequest (..))
import Application.Port.Membership.RecoverOwner (RecoverOwnerRequest (..))
import Application.Port.Membership.RevokePeer (RevokePeerRequest (..))
import Domain.Book (bookMembership)
import Domain.Membership
    ( MemberExchangeKey
    , MemberRole (..)
    , MemberSigningKey
    , OrganizationId
    , OrganizationRootKey
    , PeerId
    , hashInvitationSecret
    , membershipEpoch
    , membershipOrganization
    , mkInvitationSecret
    , mkMemberExchangeKey
    , mkMemberSigningKey
    , mkOrganizationRootKey
    , ownerRecoveryMessage
    )
import Domain.Shared.Epoch (Epoch)
import Domain.Shared.Id (Id (..))
import Domain.Shared.Reason (mkReason)
import Support.Fixtures (assured)
import Support.History.Recorder

import Application.Command.Membership.ChangePeerRole qualified as ChangeRoleCmd


membershipSteps :: Recorder -> IO ()
membershipSteps r = do
    -- Membership：招待・失敗・追加・役割変更・失効・鍵更新・復旧
    let
        secondPeer = Id (UUID.fromWords64 0x0196000000007000 0x80000000000000f1)
        thirdPeer = Id (UUID.fromWords64 0x0196000000007000 0x80000000000000f2)
        inviteSecret = assured (mkInvitationSecret (BS.replicate 32 9))
    invite <-
        commit r "invite peer" \e s ->
            invitePeer
                e
                s
                ( InvitePeerRequest
                    (UTCTime (fromGregorian 2027 3 1) (secondsToDiffTime 3600))
                    (hashInvitationSecret inviteSecret)
                )
    _ <-
        commit r "invitation failure" \e s ->
            recordInvitationFailure e s (RecordInvitationFailureRequest (responseInvite invite))
    _ <-
        commit r "add peer" \e s ->
            addPeer
                e
                s
                ( AddPeerRequest
                    (responseInvite invite)
                    inviteSecret
                    secondPeer
                    (memberKey 4)
                    (memberExchange 5)
                    Bookkeeper
                )
    _ <-
        commit r "change peer role" \e s ->
            ChangeRoleCmd.changePeerRole e s (ChangePeerRoleRequest secondPeer Viewer)
    _ <-
        commit r "revoke peer" \e s ->
            revokePeer
                e
                s
                (RevokePeerRequest secondPeer (assured (either (const Nothing) Just (mkReason "端末の交換"))) Nothing 2)
    _ <- commit r "rotate data key" \e s -> recordDataKeyRotation e s (RecordDataKeyRotationRequest 3)
    _ <-
        commit r "recover owner" \e s ->
            recoverOwner
                e
                s
                ( RecoverOwnerRequest
                    thirdPeer
                    (memberKey 6)
                    (memberExchange 7)
                    rootKey
                    ( rootSignature
                        (assured (membershipOrganization (bookMembership s)))
                        (membershipEpoch (bookMembership s))
                        thirdPeer
                        (memberKey 6)
                        (memberExchange 7)
                    )
                    Nothing
                )
    _ <- commit r "attach label" \e s -> attachLabel e s (AttachLabelRequest "filed-2027" Nothing)
    pure ()


-- | Organization Root 鍵（種 3）の公開鍵。
rootKey :: OrganizationRootKey
rootKey = case Ed.secretKey (BS.replicate 32 3) of
    CryptoPassed secret -> assured (mkOrganizationRootKey (BA.convert (Ed.toPublic secret)))
    CryptoFailed _ -> error "history root key"


-- | Organization Root 鍵（種 3）による復旧の署名。
rootSignature
    :: OrganizationId -> Epoch -> PeerId -> MemberSigningKey -> MemberExchangeKey -> BS.ByteString
rootSignature org epoch peer signing exchange =
    case Ed.secretKey (BS.replicate 32 3) of
        CryptoPassed secret ->
            BA.convert
                (Ed.sign secret (Ed.toPublic secret) (ownerRecoveryMessage org epoch peer signing exchange))
        CryptoFailed _ -> error "history root key"


-- | 種から作る構成員の署名鍵。
memberKey :: Word8 -> MemberSigningKey
memberKey n = assured (mkMemberSigningKey public)
    where
        public = case Ed.secretKey (BS.replicate 32 n) of
            CryptoPassed secret -> BA.convert (Ed.toPublic secret)
            CryptoFailed _ -> error "history key"


-- | 種から作る構成員の鍵交換鍵。
memberExchange :: Word8 -> MemberExchangeKey
memberExchange n = assured (mkMemberExchangeKey public)
    where
        public = case X25519.secretKey (BS.replicate 32 n) of
            CryptoPassed secret -> BA.convert (X25519.toPublic secret)
            CryptoFailed _ -> error "history key"
