-- | 認証器との登録と認証（設計書 6.25.10）。
module Infrastructure.Passkey.Ceremony
    ( registerPasskey
    , authenticatePasskey
    , authenticateStoredCredential
    )
where

import Data.Text (Text)
import Hasskey
    ( AssertionEvidence (..)
    , Options
    , StoredCredential (..)
    , User (..)
    , authenticateChallenge
    , register
    , verifiedCredential
    )

import Data.ByteString.Lazy qualified as LBS
import Data.UUID.Types qualified as UUID

import Domain.Actor.Approval (PasskeyAssertion)
import Domain.Actor.Registry
    ( ActorCredential
    , ActorId
    , NewCredential (..)
    , OrganizationId
    , PasskeyEvidence (..)
    , credentialId
    , credentialIdBytes
    , credentialKey
    )
import Domain.Shared.Digest (Digest)
import Domain.Shared.Id (Id (..))
import Infrastructure.Passkey.Credential
import Infrastructure.Passkey.Failure
import Infrastructure.Passkey.Verify


{- | スマートフォンでパスキーを登録する。

登録だけでは所有の証明にならない。続けて 'authenticatePasskey' で
登録の Tx の ProofDigest に対する証明を得てから確定すること（6.25.8）。
-}
registerPasskey
    :: Options
    -> OrganizationId
    -> ActorId
    -> Text
    -- ^ 表示名
    -> Text
    -- ^ パスキーのラベル
    -> IO (Either PasskeyFailure (NewCredential, StoredCredential))
registerPasskey options org actor displayName label =
    case organizationRPId (uuidOf org) of
        Left _ -> pure (Left PasskeyCredentialInvalid)
        Right rpId -> do
            result <-
                register
                    options
                    rpId
                    "OWL"
                    User {
                        userId = uuidBytes actor
                        , userName = displayName
                        , userDisplayName = displayName
                        }
            pure $ case result of
                Left failure -> Left (PasskeyUnavailable failure)
                Right stored -> case newCredentialFrom label stored of
                    Just new -> Right (new, stored)
                    Nothing -> Left PasskeyCredentialInvalid
    where
        uuidOf (Id uuid) = uuid
        uuidBytes (Id uuid) = LBS.toStrict (UUID.toByteString uuid)


{- | スマートフォンで本人確認し、チャレンジに対する証拠を得る。

利用者の特定は credential ID から登録簿を引いて行う。assertion が主張する
ユーザーハンドルは特定に使わない（6.25.10）。
-}
authenticatePasskey
    :: Options
    -> OrganizationId
    -> Digest p
    -> [(ActorId, ActorCredential)]
    -> IO (Either PasskeyFailure (ActorId, PasskeyAssertion p))
authenticatePasskey options org digest candidates =
    case organizationRPId (uuidOf org) of
        Left _ -> pure (Left PasskeyCredentialInvalid)
        Right rpId ->
            case traverse storedOf candidates of
                Nothing -> pure (Left PasskeyCredentialInvalid)
                Just storedCredentials -> do
                    result <-
                        authenticateChallenge
                            options
                            rpId
                            (digestChallenge digest)
                            storedCredentials
                    pure $ case result of
                        Left failure -> Left (PasskeyUnavailable failure)
                        Right (verified, AssertionEvidence _ authData clientData signature) ->
                            case [ (actor, credential)
                                 | (actor, credential) <- candidates
                                 , credentialIdBytes (credentialId credential)
                                    == storedCredentialId (verifiedCredential verified)
                                 ] of
                                [(actor, credential)] ->
                                    let
                                        evidence =
                                            PasskeyEvidence
                                                (credentialId credential)
                                                authData
                                                clientData
                                                signature
                                    in
                                        case verifyEvidenceAssertion
                                            org
                                            digest
                                            actor
                                            (credentialId credential)
                                            (credentialKey credential)
                                            evidence of
                                            Just assertion -> Right (actor, assertion)
                                            Nothing -> Left PasskeyCredentialInvalid
                                _ -> Left PasskeyCredentialInvalid
    where
        uuidOf (Id uuid) = uuid
        storedOf (actor, credential) = storedCredentialFor org actor credential


{- | 登録したばかりのパスキーで、チャレンジに対する証拠を得る（所有の証明、AU12）。

登録簿にはまだないので、登録の結果の 'StoredCredential' で認証し、
証拠は同じ Tx に書く公開鍵で検証し直す。
-}
authenticateStoredCredential
    :: Options
    -> OrganizationId
    -> Digest p
    -> ActorId
    -> NewCredential
    -> StoredCredential
    -> IO (Either PasskeyFailure PasskeyEvidence)
authenticateStoredCredential options org digest actor new stored =
    case organizationRPId (uuidOf org) of
        Left _ -> pure (Left PasskeyCredentialInvalid)
        Right rpId -> do
            result <-
                authenticateChallenge options rpId (digestChallenge digest) [stored]
            pure $ case result of
                Left failure -> Left (PasskeyUnavailable failure)
                Right (verified, AssertionEvidence _ authData clientData signature)
                    | storedCredentialId (verifiedCredential verified)
                        /= credentialIdBytes (newCredentialId new) ->
                        Left PasskeyCredentialInvalid
                    | otherwise ->
                        let
                            evidence =
                                PasskeyEvidence
                                    (newCredentialId new)
                                    authData
                                    clientData
                                    signature
                        in
                            case verifyEvidenceAssertion
                                org
                                digest
                                actor
                                (newCredentialId new)
                                (newCredentialKey new)
                                evidence of
                                Just _ -> Right evidence
                                Nothing -> Left PasskeyCredentialInvalid
    where
        uuidOf (Id uuid) = uuid
