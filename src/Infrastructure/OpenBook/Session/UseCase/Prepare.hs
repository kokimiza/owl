-- | 確定する前の Tx の組み立て（設計書 9.5.1）。
module Infrastructure.OpenBook.Session.UseCase.Prepare
    ( UseCase
    , Prepared (..)
    , preparedTx
    , prepareUseCase
    , prepareWith
    , planUseCase
    , Judged (..)
    , judgeUnapproved
    , ProofCeremony
    , prepareConfirmed
    , commandEnvFor
    )
where

import Control.Monad (when)
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.Time.Clock (getCurrentTime)
import Data.Time.LocalTime (getTimeZone)

import Data.Map.Strict qualified as Map

import Application.Command.Env (CommandEnv (..), Committed (..), mkIdSupply)
import Application.Command.Error (AppError (..))
import Domain.Actor
    ( ActorClaim (..)
    , ActorError (ApprovalMissing)
    , ActorEvent (..)
    , ActorId
    , NewCredential
    , PasskeyEvidence
    , chooseApprover
    , draftApproval
    )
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
import Domain.Shared.Digest (Digest, HashPurpose (..), sha256)
import Domain.Shared.Id (Id (..))
import Infrastructure.Codec (approvalDigest, encodeTxBodyWithProofs, proofDigest)
import Infrastructure.Codec.Redactable (SaltSeed, SealedBody (..), newSaltSeed, sealBody)
import Infrastructure.IdGen (newIdSupply)
import Infrastructure.Lineage.RecoveryKey (recoveryVerifier)
import Infrastructure.Membership (ensurePeerKeys, founderOf)
import Infrastructure.OpenBook.Session.Branch (onOwnBranch, refuseBookWide)
import Infrastructure.OpenBook.Session.State
import Infrastructure.Passkey (PasskeyFailure (..), verifyProofAssertions)
import Infrastructure.Presence (ApprovalFailure (..), Presence (..), obtainApproval)


-- | アプリケーション層のユースケース。
type UseCase r = CommandEnv -> BookState -> Either AppError (Committed r)


-- | 確定する Tx と、承認・所有の証明の対象にした内容を決めたソルト（9.15.3）。まだ保存していない。
data Prepared r = Prepared SaltSeed (Committed r)


preparedTx :: Prepared r -> Committed r
preparedTx (Prepared _ committed) = committed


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
            (`Prepared` committed) <$> liftIO newSaltSeed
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
        state = openedState session
        approverOf presence =
            maybe (Left (Unapproved NoApprover)) (Right . NeedsApproval presence) do
                registry <- bookActors state
                chooseApprover registry (membershipEpoch (bookMembership state)) (presenceActor presence)
        isApprovalMissing = \case
            Rejected problems -> BookActorError ApprovalMissing `elem` problems
            _ -> False


{- | 足すパスキーの所有の証明を得る手順。

ProofDigest と、足すパスキー（所有者と内容）を受け取り、証明の証拠を返す。
登録したばかりのパスキーで認証する実装は呼び出し側が渡す。
-}
type ProofCeremony =
    Digest 'CredentialProofPurpose
    -> [(ActorId, NewCredential)]
    -> IO (Either PasskeyFailure [PasskeyEvidence])


{- | 本人確認を伴ってユースケースを実行し、確定する Tx を返す（6.25.2・6.25.8）。

承認・所有の証明の対象は Tx の内容そのものなので、まず下書きで判断してイベントを決め、その Tx への証明と承認を
得てから判断し直す。下書きと確定でイベントが違えば確定しない。承認する利用者を渡さなければ、主体は帳簿を開いた
主体のままで、所有の証明だけを付ける（権限は招待・端末の署名・Organization Root 鍵の署名が示す）。
-}
prepareConfirmed
    :: OpenBook
    -> Maybe (Presence, ActorId)
    -> ProofCeremony
    -> UseCase r
    -> IO (Either Failure (Prepared r))
prepareConfirmed session approval ceremony useCase = runExceptT do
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
    pure (Prepared seed committed)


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
