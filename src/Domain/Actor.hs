{- | 利用者と本人確認（設計書 6.25、FR-ACT-*）。

登録簿（'ActorRegistry'）への操作を判断する。パスキーの暗号の検証は基盤が行い、結果を事実として受け取る：
Tx の承認は 'ApprovedBy'（'verifyApproval' の結果）、足すパスキーの所有の証明は 'PasskeyAssertion'、
Organization Root 鍵の署名は 'ctxRootSigned' で渡す。ドメインはパスキーの実装を知らない。
-}
module Domain.Actor
    ( module Domain.Actor.Registry
    , module Domain.Actor.Approval
    , module Domain.Actor.Invitation
    , module Domain.Actor.Subject
    , ActorContext (..)
    , ActorCommand (..)
    , maxInvitationLength
    , decide
    , actorNameIn
    , subjectNameIn
    )
where

import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Time.Clock (NominalDiffTime, UTCTime, diffUTCTime)

import Data.Text qualified as T

import Domain.Actor.Approval
import Domain.Actor.Invitation
import Domain.Actor.Registry hiding (Actor)
import Domain.Actor.Subject
import Domain.Shared.Actor (Actor (..), actorNameText)
import Domain.Shared.Digest (Digest, HashPurpose (..))
import Domain.Shared.Epoch (Epoch, nextEpoch)
import Domain.Shared.Id (displayId)
import Domain.Shared.Reason (Reason)
import Domain.Shared.Text (isBlank)
import Domain.Shared.Validation (check, toEither)


-- | 判断する Tx の条件と、基盤が検証した事実。
data ActorContext = ActorContext {
    ctxBook :: BookId
    , ctxPeer :: PeerId
    , ctxEpoch :: Epoch
    , ctxRecordedAt :: UTCTime
    , ctxApproval :: Maybe ApprovedBy
    -- ^ この Tx の承認（'verifyApproval' で検証したもの）
    , ctxRootSigned :: Bool
    -- ^ この Tx に、検証できた Organization Root 鍵の署名がある（9.8.5）
    , ctxProofDigest :: Digest 'CredentialProofPurpose
    -- ^ この Tx の ProofDigest（基盤が正規化した Tx から作る）
    , ctxProofs :: [PasskeyAssertion 'CredentialProofPurpose]
    -- ^ 足すパスキーの所有の証明（基盤が、各証明に書かれた公開鍵で署名を検証したもの）
    , ctxDraft :: Bool
    -- ^ 下書きの判断（承認・証明の対象を決めるため）。確定の判断では偽にする
    }
    deriving stock (Eq, Show)


data ActorCommand
    = RegisterActor ActorId Text ActorRole
    | ChangeActorRole ActorId ActorRole
    | RetireActor ActorId Reason
    | AddCredential ActorId NewCredential
    | RevokeCredential ActorId CredentialId Reason
    | ChangeApprovalPolicy ApprovalPolicy
    | -- | 登録してある利用者を招く。新しい利用者は、先に 'RegisterActor' で登録する
      InviteActor InvitationId ActorId InvitationKey UTCTime
    | -- | 漏れた・要らなくなった招待を、期限を待たずに終わらせる
      WithdrawInvitation InvitationId Reason
    | -- | 招待による参加。利用者と役割は招待した側が決めている
      JoinActor InvitationId JoiningSignature ActorId NewCredential
    | -- | 復旧（6.22.5）に付随する、Owner のパスキーの初期化と追加
      RecoverOwner ActorId NewCredential
    | SignIn SessionTerms (PasskeyAssertion 'SessionPurpose)
    | -- | 記録へのパスキーの連名で始めるサインイン。本人確認は連名そのもので、証拠は記録に残さない
      SignInByApproval SessionTerms CredentialId
    | SignOut SessionId
    deriving stock (Eq, Show)


-- | 招待の最大の有効期間（24 時間）。
maxInvitationLength :: NominalDiffTime
maxInvitationLength = 24 * 60 * 60


{- | コマンドを判断する。権限（'authorizeOperation'）・所有の証明（AU12）・招待（AU9）を確かめ、
最後に、反映した後の Epoch でも AU1・AU2 が保たれることを確かめる。
-}
decide :: ActorContext -> ActorCommand -> ActorRegistry -> Either [ActorError] [ActorEvent]
decide ctx cmd reg = do
    events <- decideCommand ctx cmd reg
    let
        after = foldl' (flip (applyEvent (ctxEpoch ctx))) reg events
        e' = nextEpoch (ctxEpoch ctx)
    if policyAt e' after == ApprovalRequired && not (hasCredentialedOwnerAt e' after)
        then Left [LastOwnerCredential]
        else Right events


decideCommand :: ActorContext -> ActorCommand -> ActorRegistry -> Either [ActorError] [ActorEvent]
decideCommand ctx cmd reg = case cmd of
    RegisterActor a name role -> do
        administer
        toEither $
            (\() () -> [ActorRegistered a (T.strip name) role])
                <$> check (isNothing (findActor a reg)) (ActorAlreadyRegistered a)
                <*> check (not (isBlank name)) EmptyActorName
    ChangeActorRole a role -> do
        administer
        _ <- current a
        Right [ActorRoleChanged a role]
    RetireActor a why -> do
        administer
        actor <- known a
        if isJust (actorRetirement actor) then Left [AlreadyRetired a] else Right [ActorRetired a why]
    AddCredential a new -> do
        actor <- current a
        authorizeAddition actor
        (\() -> [CredentialAdded a new]) <$> newCredential new
    RevokeCredential a c why -> do
        administer
        actor <- known a
        case filter ((== c) . credentialId) (findCredentials actor) of
            [cred]
                | isJust (credentialRevocation cred) -> Left [AlreadyRevoked c]
                | otherwise -> Right [CredentialRevoked a c why]
            _ -> Left [UnknownCredential c]
    ChangeApprovalPolicy p -> do
        administer
        Right [ApprovalPolicyChanged p]
    InviteActor i a key expires -> do
        administer
        _ <- current a
        toEither $
            (\() () -> [ActorInvited i a key expires])
                <$> check (isNothing (findInvitation i reg)) (InvitationAlreadyIssued i)
                <*> check (within maxInvitationLength expires) (InvitationInvalid InvitationPeriodInvalid)
    WithdrawInvitation i why -> do
        administer
        _ <- openInvitation i
        Right [ActorInvitationWithdrawn i why]
    JoinActor i signature a new -> do
        invitation <- openInvitation i
        toEither $
            (\() () () -> ())
                <$> check (ctxRecordedAt ctx < invitationExpiresAt invitation) (InvitationInvalid InvitationExpired)
                <*> check (a == invitationFor invitation) (InvitationInvalid TargetMismatch)
                <*> check
                    (verifyJoining (invitationKey invitation) (registryOrganization reg) i a new signature)
                    (InvitationInvalid SecretMismatch)
        _ <- current a
        (\() -> [ActorJoined i signature, CredentialAdded a new]) <$> newCredential new
    RecoverOwner a new -> do
        actor <- current a
        toEither $
            (\() () -> ())
                <$> check (ctxRootSigned ctx) RecoveryNotAuthorized
                <*> check (roleAt e actor == Just Owner) RecoveryNotAuthorized
        let
            stopped = [credentialId c | c <- findCredentials actor, isNothing (credentialRevocation c)]
        (\() -> [ActorCredentialsReset a stopped, CredentialAdded a new]) <$> newCredential new
    SignIn terms assertion -> do
        checkSessionTerms terms
        _ <-
            verifyAssertion reg e (sessionDigest (registryOrganization reg) terms) (termsActor terms) assertion
        Right [ActorSignedIn (SessionStart terms (assertedEvidence assertion))]
    SignInByApproval terms credential -> do
        checkSessionTerms terms
        actor <- current (termsActor terms)
        toEither $
            (\() () -> [ActorSignedIn (SessionStart terms (PasskeyEvidence credential "" "" ""))])
                <$> check
                    ( credential
                        `elem` map credentialId (activeCredentialsAt e actor)
                    )
                    (UnknownCredential credential)
                <*> check
                    ( case ctxApproval ctx of
                        Just by ->
                            approvedActor by == termsActor terms
                                && approvedCredential by == credential
                                && approvedEpoch by == e
                                && (ctxDraft ctx || approvedIsVerified by)
                        Nothing -> False
                    )
                    ApprovalMissing
    SignOut s -> case findSession s reg of
        Nothing -> Left [SessionInvalid SessionUnknown]
        Just session
            | isSessionEnded session -> Left [SessionInvalid SessionEnded]
            | termsPeer (sessionTerms (sessionStart session)) /= ctxPeer ctx ->
                Left [SessionInvalid SessionOtherPeer]
            | otherwise -> Right [ActorSignedOut s]
    where
        e = ctxEpoch ctx
        administer
            | ctxDraft ctx = case (policyAt e reg, ctxApproval ctx) of
                (ApprovalOptional, _) -> Right ()
                (ApprovalRequired, Just by)
                    | approvedRole by == Owner && approvedEpoch by == e -> Right ()
                (ApprovalRequired, Just by)
                    | approvedEpoch by == e -> Left [ApproverNotPermitted (approvedActor by)]
                (ApprovalRequired, _) -> Left [ApprovalMissing]
            | otherwise = authorizeOperation reg e ActorAdministration (ctxApproval ctx)
        known a = maybe (Left [UnknownActor a]) Right (findActor a reg)
        current a = do
            actor <- known a
            if isJust (actorRetirement actor) then Left [RetiredActor a] else Right actor
        openInvitation i = do
            invitation <- maybe (Left [InvitationInvalid InvitationUnknown]) Right (findInvitation i reg)
            case invitationStatus invitation of
                InvitationOpen -> Right invitation
                InvitationUsed -> Left [InvitationInvalid InvitationConsumed]
                InvitationWithdrawnFor _ -> Left [InvitationInvalid InvitationWithdrawn]
        within limit expires =
            ctxRecordedAt ctx < expires && diffUTCTime expires (ctxRecordedAt ctx) <= limit
        checkSessionTerms terms =
            toEither $
                (\() () () -> ())
                    <$> check
                        (isNothing (findSession (termsSession terms) reg))
                        (SessionAlreadyStarted (termsSession terms))
                    <*> check
                        ( termsPeer terms == ctxPeer ctx
                            && termsBook terms == ctxBook ctx
                            && termsEpoch terms == e
                            && termsStartedAt terms == ctxRecordedAt ctx
                        )
                        (SessionInvalid SessionTermsMismatch)
                    <*> check
                        ( termsStartedAt terms < termsExpiresAt terms
                            && diffUTCTime (termsExpiresAt terms) (termsStartedAt terms) <= maxSessionLength
                        )
                        (SessionInvalid SessionPeriodInvalid)

        -- AU13：利用者の最初のパスキーは ApprovalOptional なら端末の署名で足せる。
        -- それ以外は Owner か本人の既存のパスキーの承認を求める。足すパスキー自身は Tx の Epoch では未登録なので数えられない（AU12）。
        authorizeAddition actor =
            let
                a = actorId actor
                firstKey = null (activeCredentialsAt e actor)
            in
                case (policyAt e reg, ctxApproval ctx) of
                    (ApprovalOptional, Nothing)
                        | firstKey -> Right ()
                        | otherwise -> Left [CredentialAdditionNotAuthorized a]
                    (ApprovalRequired, Nothing) -> Left [ApprovalMissing]
                    (policy, Just by)
                        | ctxDraft ctx
                        , approvedRole by == Owner || approvedActor by == a ->
                            Right ()
                        | ctxDraft ctx && policy == ApprovalOptional ->
                            Left [CredentialAdditionNotAuthorized a]
                        | approvedEpoch by /= e -> Left [ApprovalInvalid OtherEpoch]
                        | approvedRole by == Owner || approvedActor by == a -> Right ()
                        | policy == ApprovalOptional -> Left [CredentialAdditionNotAuthorized a]
                        | otherwise -> Left [ApproverNotPermitted (approvedActor by)]

        -- AU12：足すパスキーの所有の証明を、同じ Tx の公開鍵で確かめる。
        newCredential new =
            let
                c = newCredentialId new
                proven p =
                    assertedCredential p == c
                        && assertedKey p == newCredentialKey new
                        && assertedChallenge p == ctxProofDigest ctx
                        && assertedOrganization p == registryOrganization reg
                        && assertedUserVerified p
            in
                toEither $
                    (\() () () -> ())
                        <$> check (isNothing (findCredentialOwner c reg)) (CredentialAlreadyRegistered c)
                        <*> check (not (isBlank (newCredentialLabel new))) EmptyCredentialLabel
                        <*> check
                            (ctxDraft ctx || any proven (ctxProofs ctx))
                            (CredentialProofInvalid c)


-- | 登録した利用者の表示名。登録簿になければ短縮 ID。
actorNameIn :: Maybe ActorRegistry -> ActorId -> Text
actorNameIn registry actor = maybe (displayId actor) actorName (registry >>= findActor actor)


-- | 記録の主体の名前。登録した利用者は登録簿の表示名、ほかは記録の名前。
subjectNameIn :: Maybe ActorRegistry -> Actor -> Text
subjectNameIn registry subject = case subject of
    User (Registered actor) -> actorNameIn registry actor
    User (SignedIn actor _) -> actorNameIn registry actor
    User (Approved actor _) -> actorNameIn registry actor
    _ -> actorNameText subject
