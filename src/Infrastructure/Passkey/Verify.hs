-- | 記録に付いた承認と所有の証明の検証（設計書 6.25.4）。
module Infrastructure.Passkey.Verify
    ( isAnswered
    , verifyEvidenceAssertion
    , verifyApprovalEvidence
    , verifyProofAssertions
    )
where

import Data.ByteString (ByteString)
import Data.Maybe (fromMaybe)
import Hasskey
    ( AssertionEvidence (..)
    , StoredCredential (..)
    , es256KeyFromBytes
    , verifiedCredential
    , verifyEvidence
    )

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.UUID.Types qualified as UUID

import Domain.Actor.Approval (ApprovedBy, PasskeyAssertion, verifyApproval)
import Domain.Actor.Assertion (PasskeyAssertion (..))
import Domain.Actor.Registry
    ( ActorError (..)
    , ActorId
    , ApprovalFlaw (..)
    , CredentialId
    , NewCredential (..)
    , OrganizationId
    , PasskeyEvidence (..)
    , PasskeyPublicKey
    , credentialId
    , credentialIdBytes
    , credentialKey
    , findCredentials
    , passkeyPublicKeyBytes
    )
import Domain.Shared.Digest (Digest, HashPurpose (..))
import Domain.Shared.Epoch (Epoch)
import Domain.Shared.Id (Id (..))
import Infrastructure.Passkey.Credential

import Domain.Actor.Registry qualified as Registry


{- | 記録に残した証拠を検証し、事実にする。

RP ID・client data・UP・UV・署名の検証は hasskey の 'verifyEvidence' が行う。
credential ID が期待と違う証拠は受け付けない。
-}
verifyEvidenceAssertion
    :: OrganizationId
    -> Digest p
    -> ActorId
    -> CredentialId
    -> PasskeyPublicKey
    -> PasskeyEvidence
    -> Maybe (PasskeyAssertion p)
verifyEvidenceAssertion org digest actor credential key evidence
    | isAnswered org (digestChallenge digest) actor credential key evidence =
        Just (PasskeyAssertion org key digest True evidence)
    | otherwise = Nothing


-- | そのパスキーが、この組織の RP ID で、チャレンジに答えたか。
isAnswered
    :: OrganizationId
    -> ByteString
    -> ActorId
    -> CredentialId
    -> PasskeyPublicKey
    -> PasskeyEvidence
    -> Bool
isAnswered org challenge actor credential key evidence =
    evidenceCredential evidence == credential && fromMaybe False do
        rpId <- either (const Nothing) Just (organizationRPId (uuidOf org))
        es256 <- es256KeyFromBytes (BS.drop 1 (passkeyPublicKeyBytes key))
        let
            stored =
                StoredCredential {
                    storedRPId = rpId
                    , storedCredentialId = credentialIdBytes credential
                    , storedKey = es256
                    , storedUserId = Just (uuidBytes actor)
                    }
            PasskeyEvidence _ authData clientData signature = evidence
            kept =
                AssertionEvidence
                    (credentialIdBytes (evidenceCredential evidence))
                    authData
                    clientData
                    signature
        verified <-
            either
                (const Nothing)
                Just
                (verifyEvidence stored challenge kept)
        pure (storedCredentialId (verifiedCredential verified) == credentialIdBytes credential)
    where
        uuidOf (Id uuid) = uuid
        uuidBytes (Id uuid) = LBS.toStrict (UUID.toByteString uuid)


{- | Tx の承認の証拠を、Tx の Epoch の登録簿で検証する（6.25.4）。

署名の検証に失敗した証拠は、承認として数えない。
-}
verifyApprovalEvidence
    :: Registry.ActorRegistry
    -> Epoch
    -> Digest 'ApprovalPurpose
    -> ActorId
    -> PasskeyEvidence
    -> Either [ActorError] ApprovedBy
verifyApprovalEvidence registry epoch digest actor evidence =
    case Registry.findActor actor registry of
        Nothing -> Left [UnknownActor actor]
        Just found ->
            case filter ((== evidenceCredential evidence) . credentialId) (findCredentials found) of
                [credential] ->
                    case verifyEvidenceAssertion
                        (Registry.registryOrganization registry)
                        digest
                        actor
                        (credentialId credential)
                        (credentialKey credential)
                        evidence of
                        Just assertion -> verifyApproval registry epoch digest actor assertion
                        Nothing -> Left [ApprovalInvalid SignatureInvalid]
                _ -> Left [UnknownCredential (evidenceCredential evidence)]


{- | 足すパスキーの所有の証明を、同じ Tx の公開鍵で検証する（AU12）。

検証できた証明だけを事実として返す。証明は権限に数えない。
-}
verifyProofAssertions
    :: OrganizationId
    -> Digest 'CredentialProofPurpose
    -> [(ActorId, NewCredential)]
    -> [PasskeyEvidence]
    -> [PasskeyAssertion 'CredentialProofPurpose]
verifyProofAssertions org digest newCredentials proofs =
    [ assertion
    | (actor, new) <- newCredentials
    , proof <- proofs
    , Just assertion <-
        [ verifyEvidenceAssertion
            org
            digest
            actor
            (newCredentialId new)
            (newCredentialKey new)
            proof
        ]
    ]
