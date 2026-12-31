-- | ユースケースの実行：判断・本人確認・確定した Tx の追記。
module Infrastructure.OpenBook.Session.UseCase
    ( UseCase
    , Prepared (..)
    , preparedTx
    , runUseCase
    , uniteBranches
    , prepareUseCase
    , planUseCase
    , Judged (..)
    , judgeUnapproved
    , ProofCeremony
    , prepareConfirmed
    , prepareRecovery
    , prepareInvitation
    , commandEnvFor
    , saveCommitted
    )
where

import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.IORef (newIORef, readIORef)
import Eyrie (AppendFailure (..), localStore)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Application.Command.Env
    ( CommandEnv
    , Committed (..)
    )
import Domain.Actor.Registry (OrganizationId)
import Domain.Authority.Speaker (speakerOf)
import Domain.Book (BookId, TxHeader (..), bookMembership)
import Domain.Event (DomainEvent (ActorEvent, MembershipEvent), isBookWide)
import Domain.Membership
    ( MembershipEvent (PeerAdded, PeerInvited, PeerRoleChanged)
    , membershipOrganization
    )
import Domain.Sandbox (SandboxBook, SandboxError (SandboxCanonicalOnly), recordInSandbox)
import Domain.Shared.Digest (digestHex)
import Domain.Shared.Id (Id (..))
import Infrastructure.Crypto.Recovery (RecoveryCode)
import Infrastructure.Lineage.Application (txOf)
import Infrastructure.Lineage.Chronicle (Chronicle (..))
import Infrastructure.Lineage.Recording
    ( Founding (..)
    , OpenLineage
    , Statement (..)
    , Through (..)
    , Trouble (..)
    , foundLineage
    , noticesOf
    , planIn
    , readBook
    , readOn
    , recordPlanned
    )
import Infrastructure.Lineage.RecoveryKey (RecoveryKey)
import Infrastructure.Lineage.Sandbox (appendSandboxTx)
import Infrastructure.OpenBook.Session.Lineage (deskFor, noticeChecks, recordFolder, storeErrorOf)
import Infrastructure.OpenBook.Session.Sandbox
import Infrastructure.OpenBook.Session.State
import Infrastructure.OpenBook.Session.UseCase.Prepare
import Infrastructure.Passkey (PasskeyFailure (..))
import Infrastructure.Presence (ApprovalFailure (..))
import Infrastructure.Store.Identity (saveIdentityWithOrganization)
import Infrastructure.Store.Tx
    ( LoadReport (..)
    , StoreError (..)
    , StoreReason (..)
    , StoredBook (..)
    , appendKnown
    , storedTips
    )
import Infrastructure.Sync.Store (mergeIfPossible)
import Infrastructure.Timing (Stage (..), measure)
import Query.NetworkPulse (TrustCheck (..))


{- | ユースケースを実行し、確定した Tx を保存する。拒否・保存の失敗では帳簿もセッションも変わらない。
ponytail: 時間帯は端末のもの。帳簿の時間帯（IANA 名）への変換は時間帯データベースを入れるときに行う。
-}
runUseCase :: OpenBook -> UseCase r -> IO (Either Failure (OpenBook, r))
runUseCase session useCase = case openedSource session of
    InSandbox sandbox -> simulateUseCase session sandbox useCase
    Canonical -> recordUseCase session useCase


{- | ユースケースを仮想帳簿で実行し、仮想帳簿にだけ保存する（6.24.8、MG16）。判断は正本と同じハンドラで行う。
正本の記録ではないので、本人の確認が要る操作もスマートフォンを求めず、計画の表示と同じ下書きの承認で判断する。
-}
simulateUseCase :: OpenBook -> SandboxBook -> UseCase r -> IO (Either Failure (OpenBook, r))
simulateUseCase session sandbox useCase = runExceptT do
    committed <- ExceptT (planUseCase session useCase)
    let
        header = committedTx committed
        events = toList (committedEvents committed)
    recorded <- liftEither (first SandboxRefused (recordInSandbox header events sandbox))
    book <- maybe (throwError (SandboxRefused SandboxCanonicalOnly)) pure (openedRepository session)
    org <-
        maybe
            (throwError (SandboxRefused SandboxCanonicalOnly))
            pure
            (membershipOrganization (bookMembership (openedState session)))
    digest <-
        withExceptT NotSaved . ExceptT . measure (openedTiming session) Saving $
            appendSandboxTx
                (openedKeys session)
                (openedRoot session)
                (openedPeer session)
                book
                org
                sandbox
                header
                events
    pure
        ( sandboxRecorded recorded header digest events (committedState committed) session
        , committedResponse committed
        )


recordUseCase :: OpenBook -> UseCase r -> IO (Either Failure (OpenBook, r))
recordUseCase session useCase = runExceptT do
    united <- ExceptT (first NotSaved <$> uniteBranches session)
    env <- liftIO (commandEnvFor united)
    prepared <- ExceptT (prepareWith env united useCase)
    ExceptT $
        saveCommitted united prepared >>= \case
            Left stale@(NotSaved (Stale _ _)) ->
                decideAgain united env useCase prepared >>= maybe (pure (Left stale)) (uncurry saveCommitted)
            result -> pure result


{- | 判断の後に別の記録が加わっていたとき、読み直して一度だけ判断をやり直す（9.5.1）。
同じ識別子・時刻で判断して、確定するイベントが同じになるときだけ返す。違えば、利用者が見て決めた内容と
変わるので確定しない。承認の対象は Tx の内容（親を含む）なので、承認が要る操作もやり直さない（6.25.2）。
-}
decideAgain
    :: OpenBook -> CommandEnv -> UseCase r -> Prepared r -> IO (Maybe (OpenBook, Prepared r))
decideAgain session env useCase prepared =
    (reopenBook session >>= either (pure . Left) uniteBranches) >>= \case
        Right latest
            | not (openedDiverged latest)
            , Right (Settled again) <- judgeUnapproved latest (useCase env (openedState latest))
            , toList (committedEvents again) == toList (committedEvents (preparedTx prepared)) ->
                prepareWith env latest useCase >>= \case
                    Right prepared' -> pure (Just (latest, prepared'))
                    Left _ -> pure Nothing
        _ -> pure Nothing


{- | 同期で受け取ってまだ統合していない分岐があれば、記録する前に統合して開き直す（9.11.7）。
統合の順番を待つ間も記帳を断らない。競合があれば分岐のまま返す（記録は自端末の系列に続ける。9.5.2）。
-}
uniteBranches :: OpenBook -> IO (Either StoreError OpenBook)
uniteBranches session
    | openedDiverged session = runExceptT do
        (conflict, _) <-
            ExceptT (mergeIfPossible (openedKeys session) (openedRoot session) (openedPeer session))
        maybe (ExceptT (reopenBook session)) (const (pure session)) conflict
    | otherwise = pure (Right session)


{- | 確定した Tx を、承認・所有の証明に使った内容のまま保存する（6.25.2、9.15.3）。
保存の失敗では帳簿もセッションも変わらない。
-}
saveCommitted :: OpenBook -> Prepared r -> IO (Either Failure (OpenBook, r))
saveCommitted session _
    -- 正本に書く唯一の入口なので、仮想帳簿の判断を正本に書かないことをここで守る（MG16）
    | InSandbox _ <- openedSource session = pure (Left (SandboxRefused SandboxCanonicalOnly))
saveCommitted session prepared@(Prepared _ c _)
    | Just held <- openedLineage session = saveInLineage session held prepared
    | Just founding <- openedFounding session
    , Just book <- openedRepository session
    , Just org <- membershipOrganization (bookMembership (committedState c)) =
        foundAndSave session founding book org prepared
    -- 招待・復旧・登録の連名を検証するには記録が要る。複合操作でも一部だけ保存しない。
    | any changesAuthority (committedEvents c) =
        pure (Left (NotSaved (MissingIdentity (recordFolder (openedRoot session)))))
    where
        changesAuthority event@ActorEvent {} = isBookWide event
        changesAuthority (MembershipEvent PeerAdded {}) = True
        changesAuthority (MembershipEvent PeerInvited {}) = True
        changesAuthority (MembershipEvent PeerRoleChanged {}) = True
        changesAuthority _ = False
saveCommitted session (Prepared seed c _) = do
    saved <-
        measure (openedTiming session) Saving $
            appendKnown
                (openedKeys session)
                seed
                (openedRoot session)
                (openedPeer session)
                (openedStored session)
                (openedTips session)
                (committedTx c)
                (toList (committedEvents c))
                (committedCredentialProofs c)
    pure case saved of
        Left e -> Left (NotSaved e)
        Right (stored, number, digest) ->
            Right
                ( session {
                    openedTips = storedTips stored
                    , openedHistory =
                        Map.insert
                            (txId (committedTx c))
                            digest
                            (openedHistory session)
                    , -- 分岐が残っていれば、判断は自端末の系列だけで行った。見せるのは、相手の系列も合わせた帳簿
                      openedState = if openedDiverged session then storedState stored else committedState c
                    , openedTxHistory =
                        openedTxHistory session
                            <> [(committedTx c, toList (committedEvents c))]
                    , openedAuthors = Map.insert (txId (committedTx c)) (openedPeer session) (openedAuthors session)
                    , openedReport = storedReport stored
                    , openedChecks =
                        TxSealed number (T.take 12 (digestHex digest))
                            : [PendingFound (length pending) | pending@(_ : _) <- [reportPending (storedReport stored)]]
                    , openedStored = stored
                    }
                , committedResponse c
                )


{- | eyrie の記録に書く。保存した後の失敗は注意として返るので、ここで失敗になるのは書く前だけである。

計画は準備のときに作ってある。承認と所有の証明は、計画した記録への連名としてここで得る。
得られなければ、承認を得られなかったとして返す。承認なしの確定へは切り替えない（AU5）。
-}
saveInLineage :: OpenBook -> OpenLineage -> Prepared r -> IO (Either Failure (OpenBook, r))
saveInLineage session held (Prepared _ c signing) = case openedRepository session of
    Nothing -> pure (Left (NotSaved (MissingIdentity (openedRoot session))))
    Just book -> do
        let
            desk = deskFor (openedKeys session) (openedPeer session) book
            at = localStore (recordFolder (openedRoot session))
            statement =
                Statement
                    ThisDevice
                    (txActor (committedTx c))
                    Nothing
                    Nothing
                    (txRecordedAt (committedTx c))
                    (committedEvents c)
                    []
                    (const Nothing)
        planned' <- case signing of
            Just plan -> pure (Right plan)
            Nothing -> do
                failed <- newIORef Nothing
                asked <- newIORef False
                fmap (\record -> SigningPlan record (const Nothing) failed asked)
                    <$> planIn desk held statement
        case planned' of
            Left trouble -> pure (Left (NotSaved (storeErrorOf (openedRoot session) trouble)))
            Right plan -> do
                written <-
                    measure (openedTiming session) Saving $
                        recordPlanned desk at (signingRecord plan) (signingSigner plan)
                case written of
                    Left trouble -> Left <$> recordingFailure session plan trouble
                    Right lineage -> do
                        read' <- case openedChronicle session of
                            Just earlier -> readOn desk earlier lineage
                            Nothing -> readBook desk lineage
                        pure case read' of
                            Left trouble -> Left (NotSaved (storeErrorOf (openedRoot session) trouble))
                            Right chronicle -> Right (withChronicle session lineage chronicle, committedResponse c)


{- | 記録できなかった理由を、呼び出し側が扱う形にする。

署名を得られなかったことと、別の内容への証拠は、承認を得られなかったことである。
先端が動いていたことは、見ていた末端と今の末端を示して、判断のやり直しに回す。
-}
recordingFailure :: OpenBook -> SigningPlan -> Trouble -> IO Failure
recordingFailure session plan trouble = do
    failed <- readIORef (signingFailure plan)
    asked <- readIORef (signingAsked plan)
    case (failed, trouble) of
        (Just failure, _) -> pure (Unapproved (PresenceFailed failure))
        (_, NotRecorded (WrongSigner _))
            | asked -> pure (Unapproved (PresenceFailed PasskeyCredentialInvalid))
        (_, NotRecorded HeadsMoved) -> stale
        (_, NotRecorded NotAHead) -> stale
        _ -> pure (NotSaved (storeErrorOf (openedRoot session) trouble))
    where
        stale =
            reopenBook session >>= \case
                Right latest -> pure (NotSaved (Stale (openedTips session) (openedTips latest)))
                Left _ -> pure (NotSaved (Stale (openedTips session) []))


-- | 最初の記録で帳簿を作る。識別に組織を書くのは、記録ができてからにする。
foundAndSave
    :: OpenBook
    -> (RecoveryCode, RecoveryKey)
    -> BookId
    -> OrganizationId
    -> Prepared r
    -> IO (Either Failure (OpenBook, r))
foundAndSave session (code, recovery) book org (Prepared _ c _) = case speakerOf (txActor (committedTx c)) of
    Nothing -> pure (Left (NotSaved (StoreFailed (ExternalReason "作成する主体が分かりません"))))
    Just speaker -> do
        let
            desk = deskFor (openedKeys session) (openedPeer session) book
            at = localStore (recordFolder (openedRoot session))
            founding = Founding speaker (txRecordedAt (committedTx c)) (committedEvents c) code recovery
        made <- measure (openedTiming session) Saving (foundLineage org desk at founding)
        case made of
            Left trouble -> pure (Left (NotSaved (storeErrorOf (openedRoot session) trouble)))
            Right lineage -> do
                saveIdentityWithOrganization (openedRoot session) book (Just org)
                read' <- readBook desk lineage
                pure case read' of
                    Left trouble -> Left (NotSaved (storeErrorOf (openedRoot session) trouble))
                    Right chronicle ->
                        Right
                            ( (withChronicle session lineage chronicle) {openedFounding = Nothing}
                            , committedResponse c
                            )


-- | 記録から読んだ形で、開いた帳簿を置き換える。注意は記録のものをそのまま持つ。
withChronicle :: OpenBook -> OpenLineage -> Chronicle -> OpenBook
withChronicle session lineage chronicle =
    session {
        openedTips = map txOf (Set.toList (readUpTo chronicle)) <> beyond chronicle
        , openedDiverged = not (null (beyond chronicle))
        , openedState = chronicled chronicle
        , openedTxHistory = transcript chronicle
        , openedHistory = txDigests chronicle
        , openedAuthors = Map.map (\(Id peer) -> peer) (writtenBy chronicle)
        , openedChecks = noticeChecks (noticesOf lineage)
        , openedLineage = Just lineage
        , openedChronicle = Just chronicle
        , openedNotices = noticesOf lineage
        }
