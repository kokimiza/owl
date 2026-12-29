{- | 受信側の本人確認の検証（設計書 6.25.4・6.25.5、9.11.6）。

受け取った Tx を、祖先（親までの再生）の登録簿で確かめる。
主体の段（名乗り・登録・サインイン・承認）、所有の証明、利用者の管理の権限、
承認必須の操作をすべてここで判定し、本人確認できない Tx を
承認なしとして受け付けない（AU5・AU11）。

利用者のイベントは、対応するコマンドを 'Domain.Actor.decide' で判断し直し、
生まれるイベントが記録と一致することまで確かめる。判断の規則を二重に書かないためである。
-}
module Infrastructure.ActorValidation
    ( validateActorTx
    )
where

import Control.Monad (unless)
import Data.Aeson (Value)

import Domain.Actor
    ( ActorCommand (..)
    , ActorContext (..)
    , ActorEvent (..)
    , SessionStart (..)
    , SessionTerms (..)
    , credentialId
    , credentialKey
    , evidenceCredential
    , findSession
    , isSessionEnded
    , registryOrganization
    , sessionDigest
    , sessionStart
    , verifyClaim
    )
import Domain.Actor.Approval (ActorClaim (..), ClaimContext (..))
import Domain.Actor.RecordedEvents
import Domain.Book.Authorization (authorizeRecord)
import Domain.Book.State (BookState, bookActors, bookMembership)
import Domain.Book.Transaction (TxHeader (..), TxLink (..))
import Domain.Event (DomainEvent (..))
import Domain.Membership
    ( MembershipEvent (..)
    , membershipOrganization
    , verifyOwnerRecovery
    )
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Id (Id (..))
import Infrastructure.Codec
    ( TxBody (..)
    , approvalDigest
    , proofDigest
    )
import Infrastructure.Passkey
    ( verifyApprovalEvidence
    , verifyEvidenceAssertion
    , verifyProofAssertions
    )


{- | Tx 一つを祖先の状態で検証する。

引数の 'Value' は Tx の正規化した表現（承認・証明のダイジェストの対象）。
統合 Tx（イベントなし・System 主体）は本人確認の対象ではない。
-}
validateActorTx :: BookState -> Value -> TxBody -> Either ActorRefusal ()
validateActorTx ancestor value body = case txLink header of
    Merges _ _ -> Right ()
    _ -> case bookActors ancestor of
        Nothing -> beforeOrganization
        Just registry -> withRegistry registry
    where
        header = bodyHeader body
        events = bodyEvents body
        epoch = bodyEpoch body
        actorEvents = [event | ActorEvent event <- events]
        newCredentials = [(owner, new) | CredentialAdded owner new <- actorEvents]

        -- 組織ができる前は名乗りだけ。利用者のイベントと証明は受け付けない。
        beforeOrganization = case txActor header of
            User (Declared _)
                | null actorEvents && null (bodyCredentialProofs body) -> Right ()
            System _
                | null actorEvents && null (bodyCredentialProofs body) -> Right ()
            Rule _ _
                | null actorEvents && null (bodyCredentialProofs body) -> Right ()
            _ -> Left (ActorRejected [])

        withRegistry registry = do
            -- 組織を作る Tx 自体は祖先に登録簿がないので、ここには来ない。
            -- 別の組織の登録簿では検証しない。
            case membershipOrganization (bookMembership ancestor) of
                Just org
                    | org == registryOrganization registry -> Right ()
                _ -> Left (ActorRejected [])
            approval <- case txActor header of
                User (Approved actor evidence) ->
                    case verifyApprovalEvidence registry epoch (approvalDigest value) actor evidence of
                        Left _ -> Left InvalidApproval
                        Right approved -> Right (Just approved)
                _ -> Right Nothing
            -- 主体の段（AU6・AU10）。サインインは証拠そのものも確かめる。
            case txActor header of
                User claim -> do
                    mapLeft toActorRefusal $
                        verifyClaim
                            registry
                            (ClaimContext epoch (Id (bodyPeer body)) (txRecordedAt header))
                            claim
                            approval
                    case claim of
                        SignedIn actor session -> verifySessionEvidence registry actor session
                        _ -> Right ()
                _ -> Right ()
            -- 所有の証明：足すパスキーと一対一で、余分も欠けも許さない（AU12）。
            let
                proofs = bodyCredentialProofs body
                assertions =
                    verifyProofAssertions
                        (registryOrganization registry)
                        (proofDigest value)
                        newCredentials
                        proofs
            unless
                ( isProofPerCredential (map evidenceCredential proofs) (map snd newCredentials)
                    && length assertions == length newCredentials
                )
                (Left InvalidCredentialProof)
            -- 利用者のイベントはコマンドを判断し直して照合する。
            steps <- maybe (Left (ActorRejected [])) Right (recordedSteps actorEvents)
            commands <- traverse (commandOf registry) steps
            let
                context =
                    ActorContext {
                        ctxBook = txBook header
                        , ctxPeer = Id (bodyPeer body)
                        , ctxEpoch = epoch
                        , ctxRecordedAt = txRecordedAt header
                        , ctxApproval = approval
                        , ctxRootSigned = rootSigned
                        , ctxProofDigest = proofDigest value
                        , ctxProofs = assertions
                        , ctxDraft = False
                        }
            replayCommands context registry commands actorEvents
            -- 他の集約の承認必須の操作（6.25.5）。
            mapLeft toActorRefusal (authorizeRecord registry epoch (txLink header) events approval)

        rootSigned = any recoveryValid events
            where
                recoveryValid = \case
                    MembershipEvent (OwnerRecovered peer signing exchange root signature) ->
                        verifyOwnerRecovery
                            (bookMembership ancestor)
                            peer
                            signing
                            exchange
                            root
                            signature
                    _ -> False

        -- 続いているセッションでの記録は、始めたときの証拠を確かめ直す
        verifySessionEvidence registry actor session = case findSession session registry of
            Just found
                | not (isSessionEnded found) -> () <$ sessionAssertion registry actor (sessionStart found)
            _ -> Left InvalidSession

        commandOf registry = \case
            Commanded command -> Right command
            StartedSession start ->
                SignIn (sessionTerms start) <$> sessionAssertion registry (termsActor (sessionTerms start)) start

        sessionAssertion registry actor start =
            maybe (Left InvalidSession) Right do
                credential <- sessionCredential registry actor (sessionEvidence start)
                verifyEvidenceAssertion
                    (registryOrganization registry)
                    (sessionDigest (registryOrganization registry) (sessionTerms start))
                    actor
                    (credentialId credential)
                    (credentialKey credential)
                    (sessionEvidence start)


mapLeft :: (e -> f) -> Either e a -> Either f a
mapLeft f = either (Left . f) Right
