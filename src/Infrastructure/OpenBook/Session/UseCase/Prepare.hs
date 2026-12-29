-- | 確定する前の Tx の組み立て（設計書 9.5.1）。
module Infrastructure.OpenBook.Session.UseCase.Prepare
    ( UseCase
    , Prepared (..)
    , SigningPlan (..)
    , preparedTx
    , prepareUseCase
    , prepareWith
    , planUseCase
    , Judged (..)
    , judgeUnapproved
    , ProofCeremony
    , prepareConfirmed
    , prepareRecovery
    , prepareInvitation
    , commandEnvFor
    )
where

import Control.Monad (when)
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import Data.Foldable (toList)
import Data.IORef (IORef, newIORef, writeIORef)
import Data.Maybe (listToMaybe)
import Data.Time.Clock (getCurrentTime)
import Data.Time.LocalTime (getTimeZone)
import Eyrie (KeyFailure (..), Signer, localStore)

import Data.Map.Strict qualified as Map
import Steady.Utf8 qualified as Utf8

import Application.Command.Env (CommandEnv (..), Committed (..), mkIdSupply)
import Application.Command.Error (AppError (..))
import Domain.Actor
    ( ActorClaim (..)
    , ActorError (ApprovalMissing)
    , ActorEvent (..)
    , ActorId
    , InvitationSecret
    , NewCredential (..)
    , PasskeyEvidence (..)
    , approvalCandidates
    , chooseApprover
    , credentialId
    , credentialKey
    , draftApproval
    , invitationKeyOf
    , invitationSigningKey
    )
import Domain.Authority.Key (VerifyingKey (..))
import Domain.Book
    ( BookError (BookActorError)
    , BookState
    , TxHeader (..)
    , bookActors
    , bookMembership
    )
import Domain.Event (DomainEvent (..))
import Domain.Membership (OrganizationFounder (..), membershipEpoch, membershipOrganization)
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Digest (Digest, HashPurpose (..), parseSha256, sha256)
import Domain.Shared.Id (Id (..))
import Infrastructure.Codec (approvalDigest, encodeTxBodyWithProofs, proofDigest)
import Infrastructure.Codec.Redactable (SaltSeed, SealedBody (..), newSaltSeed, sealBody)
import Infrastructure.Crypto.Recovery (RecoveryCode, newRecoveryCode)
import Infrastructure.IdGen (newIdSupply)
import Infrastructure.Lineage.Planning (Unplanned (SignerMissing))
import Infrastructure.Lineage.Recording
    ( PlannedRecord
    , Statement (..)
    , Through (..)
    , Trouble (..)
    , planIn
    , plannedCosigners
    , recoveryKeyFor
    )
import Infrastructure.Lineage.RecoveryKey (newRecoveryKey, recoveryVerifier)
import Infrastructure.Lineage.Signing (keySigner, passkeySigner)
import Infrastructure.Membership (ensurePeerKeys, founderOf)
import Infrastructure.OpenBook.Session.Branch (onOwnBranch, refuseBookWide)
import Infrastructure.OpenBook.Session.Lineage (deskFor, recordFolder, storeErrorOf)
import Infrastructure.OpenBook.Session.State
import Infrastructure.Passkey (PasskeyFailure (..), verifyProofAssertions)
import Infrastructure.Presence
    ( ApprovalFailure (..)
    , ApprovalRequest (..)
    , Presence (..)
    , obtainApproval
    )


-- | アプリケーション層のユースケース。
type UseCase r = CommandEnv -> BookState -> Either AppError (Committed r)


{- | 確定する Tx と、承認・所有の証明の対象にした内容を決めたソルト（9.15.3）。まだ保存していない。

eyrie の記録のある帳簿では、書く計画（'SigningPlan'）も持つ。計画は下書きの判断の直後に
作り、連名する主体を見て署名の手段を用意する。保存のときに計画し直すと、承認した内容と
書く内容がずれるためである。
-}
data Prepared r = Prepared SaltSeed (Committed r) (Maybe SigningPlan)


-- | 計画した記録と、連名する主体ごとの署名の手段。署名を得られなかった理由は、保存の失敗として返すために控える。
data SigningPlan = SigningPlan {
    signingRecord :: PlannedRecord
    , signingSigner :: VerifyingKey -> Maybe Signer
    , signingFailure :: IORef (Maybe PasskeyFailure)
    , signingAsked :: IORef Bool
    }


preparedTx :: Prepared r -> Committed r
preparedTx (Prepared _ committed _) = committed


{- | ユースケースを実行し、確定する Tx を返す。まだ保存しない（'saveCommitted' で保存する）。
相手の確認を待ってから保存する手続き（ペアリングの招待側、9.10.3）が使う。

承認がないという拒否（どの操作に要るかは 'Application.Command.Run' だけが決める）を受けたら、
承認を得て判断し直す（6.25.5）。
-}
prepareUseCase :: OpenBook -> UseCase r -> IO (Either Failure (Prepared r))
prepareUseCase session useCase = commandEnvFor session >>= \env -> prepareWith env session useCase


-- | 'prepareUseCase' と同じことを、作っておいた実行文脈で行う。
prepareWith :: CommandEnv -> OpenBook -> UseCase r -> IO (Either Failure (Prepared r))
prepareWith env session useCase = runExceptT do
    basis <- liftEither (onOwnBranch session)
    judged <- liftEither (judgeUnapproved basis (useCase env (openedState basis)))
    case judged of
        Settled committed -> do
            liftEither (refuseBookWide session committed)
            planned <- liftIO (planSettled session committed)
            case planned of
                Right signing -> do
                    seed <- liftIO newSaltSeed
                    pure (Prepared seed committed signing)
                -- 方針では承認が任意でも、主体の登録など、権限の層が Owner の承認を求める記録がある。
                -- 承認を得る手段があれば、承認を伴う形で組み直す
                Left failure -> case openedPresence session >>= approverFor session of
                    Just (presence, approver) ->
                        ExceptT (prepareConfirmed session (Just (presence, approver)) noAddedPasskey useCase)
                    Nothing -> throwError failure
        NeedsApproval presence approver ->
            ExceptT (prepareConfirmed session (Just (presence, approver)) noAddedPasskey useCase)
    where
        -- 足すパスキーの所有の証明は、登録したばかりのパスキーを持つ呼び出し側だけが渡せる（'prepareConfirmed'）
        noAddedPasskey _ _ = pure (Left PasskeyCredentialInvalid)


{- | 実行した場合の判断を確かめ、確定するはずの結果を返す（計画の表示）。保存せず、スマートフォンでの確認も求めない。
承認があれば進められる操作は、下書きの承認で判断する。
-}
planUseCase :: OpenBook -> UseCase r -> IO (Either Failure (Committed r))
planUseCase session useCase = runExceptT do
    basis <- liftEither (onOwnBranch session)
    env <- liftIO (commandEnvFor session)
    let
        state = openedState basis
    judged <- liftEither (judgeUnapproved basis (useCase env state))
    planned <- case judged of
        Settled committed -> pure committed
        NeedsApproval _ approver ->
            liftEither . first Refused $
                useCase
                    env {
                        envActor = User (Registered approver)
                        , envApproval =
                            bookActors state
                                >>= \registry -> draftApproval registry (membershipEpoch (bookMembership state)) approver
                        , envDraft = True
                        }
                    state
    liftEither (refuseBookWide session planned)
    pure planned


-- | 承認なしの判断の結果。
data Judged r
    = -- | 承認なしで確定できる
      Settled (Committed r)
    | -- | この利用者の承認が要る
      NeedsApproval Presence ActorId


{- | 承認なしの判断を、そのまま確定するか、承認を求めるかに分ける。
承認を得る手段がなければ、承認がないという拒否のまま返す。
-}
judgeUnapproved :: OpenBook -> Either AppError (Committed r) -> Either Failure (Judged r)
judgeUnapproved session judged = case (judged, openedPresence session) of
    (Left e, Just presence) | isApprovalMissing e -> approverOf presence
    (Left e, _) -> Left (Refused e)
    (Right _, Just presence) | presenceAlways presence -> approverOf presence
    (Right committed, _) -> Right (Settled committed)
    where
        approverOf presence =
            maybe
                (Left (Unapproved NoApprover))
                (Right . NeedsApproval presence)
                (snd <$> approverFor session presence)
        isApprovalMissing = \case
            Rejected problems -> BookActorError ApprovalMissing `elem` problems
            _ -> False


{- | 足すパスキーの所有の証明を得る手順。

チャレンジと、足すパスキー（所有者と内容）を受け取り、証明の証拠を返す。
eyrie の記録では、チャレンジは署名文の SHA-256 である（'challengeDigest'）。
登録したばかりのパスキーで認証する実装は呼び出し側が渡す。
-}
type ProofCeremony =
    Digest 'CredentialProofPurpose
    -> [(ActorId, NewCredential)]
    -> IO (Either PasskeyFailure [PasskeyEvidence])


{- | 本人確認を伴ってユースケースを実行し、確定する Tx を返す（6.25.2・6.25.8）。

eyrie の記録のある帳簿では、下書きで判断してイベントを決め、記録を計画し、連名する主体を
見て署名の手段を用意する。承認と所有の証明は、保存のときに eyrie が渡す署名文への連名で
ある。署名文のチャレンジはその SHA-256 なので、別の記録の承認には使えない。承認する
利用者を渡さなければ、主体は帳簿を開いた主体のままで、所有の証明だけを付ける。

記録のない帳簿（今の保存）では、Tx の内容への証明と承認を得てから判断し直す。
-}
prepareConfirmed
    :: OpenBook
    -> Maybe (Presence, ActorId)
    -> ProofCeremony
    -> UseCase r
    -> IO (Either Failure (Prepared r))
prepareConfirmed session approval ceremony useCase = case openedLineage session of
    Just _ -> prepareInLineage session ThisDevice approval Nothing ceremony useCase
    Nothing -> prepareStored session approval ceremony useCase


{- | 復旧コードでユースケースを実行する準備をする（eyrie 設計書 8.11）。

登録と役割の引き上げには、Owner のパスキーの承認か復旧コードのどちらかが要る。
パスキーのない帳簿では、登録のたびに復旧コードを入れ、新しいコードを控え直す。
返すコードは、保存が済んでから呼び出し側が利用者に示す。保存できなければ、元の
コードがそのまま使える。
-}
prepareRecovery
    :: OpenBook
    -> RecoveryCode
    -> ProofCeremony
    -> UseCase r
    -> IO (Either Failure (Prepared r, RecoveryCode))
prepareRecovery session code ceremony useCase = runExceptT do
    book <- maybe (throwError (Unapproved NoApprover)) pure (openedRepository session)
    let
        desk = deskFor (openedKeys session) (openedPeer session) book
        at = localStore (recordFolder (openedRoot session))
    key <-
        ExceptT (first (NotSaved . storeErrorOf (openedRoot session)) <$> recoveryKeyFor desk at code)
            >>= maybe (throwError (Unapproved (PresenceFailed PasskeyCredentialInvalid))) pure
    nextCode <- liftIO newRecoveryCode
    nextKey <- liftIO newRecoveryKey
    prepared <-
        ExceptT
            (prepareInLineage session (Recovering key nextCode nextKey) Nothing Nothing ceremony useCase)
    pure (prepared, nextCode)


{- | 招待の秘密を伴ってユースケースを実行する準備をする（eyrie 設計書 8.11）。

参加の記録には、招待と、足すパスキーの両方が連名する。招待の秘密は記録に残らない。
記録のない帳簿では、招待の署名をイベントに残す今の形のままである。
-}
prepareInvitation
    :: OpenBook -> InvitationSecret -> ProofCeremony -> UseCase r -> IO (Either Failure (Prepared r))
prepareInvitation session secret ceremony useCase = case openedLineage session of
    Just _ -> prepareInLineage session ThisDevice Nothing (Just secret) ceremony useCase
    Nothing -> prepareStored session Nothing ceremony useCase


-- | eyrie の記録のある帳簿での準備。下書きの判断が、そのまま確定する内容である。
prepareInLineage
    :: OpenBook
    -> Through
    -> Maybe (Presence, ActorId)
    -> Maybe InvitationSecret
    -> ProofCeremony
    -> UseCase r
    -> IO (Either Failure (Prepared r))
prepareInLineage session through' approval invitation ceremony useCase = runExceptT do
    basis <- liftEither (onOwnBranch session)
    let
        state = openedState basis
    (registry, organization) <-
        maybe (throwError (Unapproved NoApprover)) pure $
            (,) <$> bookActors state <*> membershipOrganization (bookMembership state)
    env <- liftIO (commandEnvFor session)
    seed <- liftIO newSaltSeed
    let
        epoch = membershipEpoch (bookMembership state)
        approver = snd <$> approval
        claimed = maybe (openedActor session) (User . Registered) approver
        credentialsOf actor =
            [credential | (holder, credential) <- approvalCandidates registry epoch, holder == actor]
        approving = approver >>= listToMaybe . credentialsOf
    draft <-
        liftEither . first Refused $
            useCase
                env {
                    envActor = claimed
                    , envApproval = approver >>= draftApproval registry epoch
                    , envDraft = True
                    }
                state
    -- 確定できない操作に、本人の確認を求めない
    liftEither (refuseBookWide session draft)
    let
        events = toList (committedEvents draft)
        added = [(owner, new) | ActorEvent (CredentialAdded owner new) <- events]
        invited = case invitation of
            Just _ ->
                listToMaybe
                    [ (owner, invitationId)
                    | ActorEvent (ActorJoined invitationId _) <- events
                    , (owner, _) <- added
                    ]
            Nothing -> Nothing
        -- 承認する利用者は、段を書かず、使った権限で示す。証拠は連名そのものである
        acting = case (approver, approving) of
            (Just actor, Just credential) ->
                User (Approved actor (PasskeyEvidence (credentialId credential) "" "" ""))
            _ -> claimed
        statement =
            Statement
                through'
                acting
                Nothing
                invited
                (txRecordedAt (committedTx draft))
                (committedEvents draft)
                []
                (const Nothing)
    planned' <- ExceptT (planStatement session statement)
    failed <- liftIO (newIORef Nothing)
    asked <- liftIO (newIORef False)
    let
        signerOf key = case key of
            InvitationVerifier public
                | Just secret <- invitation
                , invitationKeyOf secret == public ->
                    Just (keySigner (invitationSigningKey secret))
            PasskeyVerifier public
                | Just (actor, credential) <- approverCredential public ->
                    Just (passkeySigner (answering failed asked (approveWith actor credential)))
                | Just addedOne <- listToMaybe [(o, n) | (o, n) <- added, newCredentialKey n == public] ->
                    Just (passkeySigner (answering failed asked (proveWith addedOne)))
            _ -> Nothing
        approverCredential public = do
            (presence, actor) <- approval
            credential <- approving
            if credentialKey credential == public
                then Just ((presence, actor), credential)
                else Nothing
        approveWith (presence, actor) credential challenge =
            presenceConfirm
                presence
                ( ApprovalRequest
                    organization
                    (challengeDigest challenge)
                    actor
                    [credential]
                    events
                )
        proveWith addedOne challenge =
            ceremony (challengeDigest challenge) [addedOne] >>= \case
                Right (evidence : _) -> pure (Right evidence)
                Right [] -> pure (Left PasskeyCredentialInvalid)
                Left failure -> pure (Left failure)
    liftEither (covered session planned' signerOf)
    pure (Prepared seed draft (Just (SigningPlan planned' signerOf failed asked)))


-- | 署名の手段を用意できない連名者がいれば、署名を求める前に断る。
covered :: OpenBook -> PlannedRecord -> (VerifyingKey -> Maybe Signer) -> Either Failure ()
covered session planned' signerOf =
    case [key | key <- Map.elems (plannedCosigners planned'), Nothing <- [signerOf key]] of
        key : _ ->
            Left (NotSaved (storeErrorOf (openedRoot session) (NotPlanned (SignerMissing key))))
        [] -> Right ()


{- | 署名を求められたことと、得られなかった理由を控える。

理由は保存の失敗として返す。控えないと、承認を得られなかったことが保存の失敗に
化けて、承認なしで確定し直す余地に見える。
-}
answering
    :: IORef (Maybe PasskeyFailure)
    -> IORef Bool
    -> (ByteString -> IO (Either PasskeyFailure PasskeyEvidence))
    -> ByteString
    -> IO (Either KeyFailure PasskeyEvidence)
answering failed asked answer challenge = do
    writeIORef asked True
    answer challenge >>= \case
        Right evidence -> pure (Right evidence)
        Left failure -> do
            writeIORef failed (Just failure)
            pure (Left Declined)


{- | チャレンジを、本人確認の手順が受け取るダイジェストの形にする。

ダイジェストの生のバイト列が、そのままチャレンジである（'Infrastructure.Passkey.digestChallenge'）。
-}
challengeDigest :: ByteString -> Digest p
challengeDigest challenge =
    maybe (sha256 challenge) id (parseSha256 (Utf8.decodeUtf8 (convertToBase Base16 challenge)))


-- | 承認なしで確定できる操作を、eyrie の記録で計画する。連名が要るものは、ここでは書けない。
planSettled :: OpenBook -> Committed r -> IO (Either Failure (Maybe SigningPlan))
planSettled session committed = case openedLineage session of
    Nothing -> pure (Right Nothing)
    Just _ -> runExceptT do
        planned' <-
            ExceptT . planStatement session $
                Statement
                    ThisDevice
                    (txActor (committedTx committed))
                    Nothing
                    Nothing
                    (txRecordedAt (committedTx committed))
                    (committedEvents committed)
                    []
                    (const Nothing)
        liftEither (covered session planned' (const Nothing))
        failed <- liftIO (newIORef Nothing)
        asked <- liftIO (newIORef False)
        pure (Just (SigningPlan planned' (const Nothing) failed asked))


planStatement :: OpenBook -> Statement -> IO (Either Failure PlannedRecord)
planStatement session statement = case (openedLineage session, openedRepository session) of
    (Just held, Just book) ->
        first (NotSaved . storeErrorOf (openedRoot session))
            <$> planIn (deskFor (openedKeys session) (openedPeer session) book) held statement
    _ -> pure (Left (Unapproved NoApprover))


-- | 今の保存の帳簿での準備。承認・所有の証明の対象は Tx の内容そのものである。
prepareStored
    :: OpenBook
    -> Maybe (Presence, ActorId)
    -> ProofCeremony
    -> UseCase r
    -> IO (Either Failure (Prepared r))
prepareStored session approval ceremony useCase = runExceptT do
    state <- openedState <$> liftEither (onOwnBranch session)
    (registry, organization) <-
        maybe (throwError (Unapproved NoApprover)) pure $
            (,) <$> bookActors state <*> membershipOrganization (bookMembership state)
    env <- liftIO (commandEnvFor session)
    seed <- liftIO newSaltSeed
    let
        epoch = membershipEpoch (bookMembership state)
        approver = snd <$> approval
        claimed = maybe (openedActor session) (User . Registered) approver
        judge given = liftEither (first Refused (useCase given state))
    draft <-
        judge
            env {
                envActor = claimed
                , envApproval = approver >>= draftApproval registry epoch
                , envDraft = True
                }
    -- 確定できない操作に、本人の確認を求めない
    liftEither (refuseBookWide session draft)
    let
        events = toList (committedEvents draft)
        added = [(owner, new) | ActorEvent (CredentialAdded owner new) <- events]
        -- 対象は、署名して保存する形（抹消できる値はハッシュ。9.15.3）
        contentWith proofs =
            liftEither . first (const (Unapproved DraftChanged)) $
                signedBody . sealBody seed
                    <$> encodeTxBodyWithProofs
                        (`Map.lookup` openedHistory session)
                        (openedPeer session)
                        epoch
                        (committedTx draft) {txActor = claimed}
                        events
                        proofs
    proofTarget <- proofDigest <$> contentWith []
    proofs <-
        if null added
            then pure []
            else withExceptT (Unapproved . PresenceFailed) (ExceptT (ceremony proofTarget added))
    let
        proven =
            env {
                envActor = claimed
                , envCredentialProofs = proofs
                , envProofAssertions = verifyProofAssertions organization proofTarget added proofs
                , envProofDigest = proofTarget
                }
    confirmed <- case approval of
        Nothing -> pure proven
        Just (presence, actor) -> do
            target <- approvalDigest <$> contentWith proofs
            (claim, by) <-
                withExceptT Unapproved (ExceptT (obtainApproval presence registry epoch actor target events))
            pure proven {envActor = User claim, envApproval = Just by}
    committed <- judge confirmed
    when (toList (committedEvents committed) /= events) (throwError (Unapproved DraftChanged))
    pure (Prepared seed committed Nothing)


-- | ユースケースの実行文脈を作る（時計・時間帯・新しい識別子・主体）。
commandEnvFor :: OpenBook -> IO CommandEnv
commandEnvFor session = do
    now <- getCurrentTime
    zone <- getTimeZone now
    ids <- newIdSupply
    let
        supply i = case (openedRepository session, openedTips session, i) of
            (Just (Id repository), [], 1) -> repository
            _ -> ids i
    founder <- case (openedRepository session, openedFounding session) of
        (Just (Id repository), Just (_, recovery))
            | membershipOrganization (bookMembership (openedState session)) == Nothing -> do
                ensured <- ensurePeerKeys (openedKeys session) repository (openedPeer session)
                pure do
                    (signing, exchange) <- either (const Nothing) Just ensured
                    root <- recoveryVerifier recovery
                    pure (OrganizationFounder (Id (openedPeer session)) root signing exchange)
        (Just (Id repository), Nothing)
            | membershipOrganization (bookMembership (openedState session)) == Nothing ->
                founderOf (openedKeys session) repository (openedPeer session)
        _ -> pure Nothing
    pure
        ( CommandEnv
            (openedActor session)
            now
            zone
            (mkIdSupply supply)
            (Id (openedPeer session))
            founder
            Nothing
            []
            []
            (sha256 "")
            False
        )


-- | 承認を得る手段と、承認する利用者。選べなければ、ない。
approverFor :: OpenBook -> Presence -> Maybe (Presence, ActorId)
approverFor session presence =
    (presence,) <$> do
        registry <- bookActors (openedState session)
        chooseApprover
            registry
            (membershipEpoch (bookMembership (openedState session)))
            (presenceActor presence)
