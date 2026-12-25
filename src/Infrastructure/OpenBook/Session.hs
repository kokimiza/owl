{- | 開いている帳簿：純粋なユースケースを包む IO の外殻（Functional Core, Imperative Shell。設計書 3.2）。

帳簿を読み込み（'openBook'）、ユースケースに時計・時間帯・新しい識別子・主体を渡し、確定した Tx を
Canonical Store に追記する（'runUseCase'）。ドメインとユースケースは永続化を知らず、状態を引数で受け取って
イベントと新しい状態を返すだけである。読込と追記はここで一度ずつ行う（設計書 10.3）。
プレゼンテーション層が使ってよい Infrastructure はこのモジュールだけで、@Store.*@ を直接使わない。
-}
module Infrastructure.OpenBook.Session
    ( OpenBook (..)
    , Failure (..)
    , StoreError (..)
    , StoreReason (..)
    , IntegrityProblem (..)
    , LoadReport (..)
    , RollbackSign (..)
    , openBook
    , reopenBook
    , KeyStore
    , osKeyStore
    , UseCase
    , runUseCase
    , prepareUseCase
    , planUseCase
    , prepareConfirmed
    , ProofCeremony
    , Prepared
    , preparedTx
    , saveCommitted
    , Presence (..)
    , ApprovalRequest (..)
    , ApprovalFailure (..)

      -- * 帳簿の検査・ロックの解除・バックアップと復元（9.4・9.5.3・9.14）
    , BookCheck (..)
    , checkBook
    , LockOwner (..)
    , unlockBook
    , loadLock
    , BackupError (..)
    , BackupDamage (..)
    , BackupReport (..)
    , RestoreReport (..)
    , Restored (..)
    , backupBook
    , verifyBackup
    , restoreBook
    , initializeBook
    , migrateBook
    , RecoveryCode
    , newRecoveryCode
    , recoveryWords
    , prepareBook
    , RecoveryCheck (..)
    , chooseRecoveryCheck
    , isConfirmedBy
    , displayRecoveryCode
    , readRecoveryCode
    , recoverBookKeys
    , rotateBookKeys
    )
where

import Control.Monad (when)
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.Time.Clock (getCurrentTime)
import Data.Time.LocalTime (getTimeZone)
import Data.UUID.Types (UUID)
import System.FilePath ((</>))

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Application.Command.Env (CommandEnv (..), Committed (..), mkIdSupply)
import Application.Command.Error (AppError (..))
import Domain.Actor
    ( ActorClaim (..)
    , ActorError (ApprovalMissing)
    , ActorEvent (..)
    , ActorId
    , NewCredential
    , PasskeyEvidence
    , draftApproval
    )
import Domain.Book
    ( BookError (BookActorError)
    , BookState
    , TxHeader (..)
    , bookActors
    , bookEvidence
    , bookMembership
    )
import Domain.Book.Transaction (isDiverged)
import Domain.Event (DomainEvent (..))
import Domain.Membership (membershipEpoch, membershipOrganization)
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Digest (Digest, HashPurpose (..), TxDigest, digestHex, sha256)
import Domain.Shared.Id (Id (..), Kind (..))
import Infrastructure.Backup
    ( BackupDamage (..)
    , BackupError (..)
    , BackupReport (..)
    , RestoreReport (..)
    , Restored (..)
    , backupBook
    , restoreBook
    , verifyBackup
    )
import Infrastructure.Codec (TxBody (..), approvalDigest, encodeTxBodyWithProofs, proofDigest)
import Infrastructure.Codec.Redactable (SaltSeed, SealedBody (..), newSaltSeed, sealBody)
import Infrastructure.Crypto.KeyStore (KeyStore, osKeyStore)
import Infrastructure.Crypto.Recovery
    ( RecoveryCode
    , displayRecoveryCode
    , newRecoveryCode
    , readRecoveryCode
    , recoveryWords
    )
import Infrastructure.Crypto.RecoveryCheck (RecoveryCheck (..), chooseRecoveryCheck, isConfirmedBy)
import Infrastructure.IdGen (newIdSupply)
import Infrastructure.Membership (founderOf)
import Infrastructure.Passkey (PasskeyFailure (..), verifyProofAssertions)
import Infrastructure.Presence
    ( ApprovalFailure (..)
    , ApprovalRequest (..)
    , Presence (..)
    , chooseApprover
    , obtainApproval
    )
import Infrastructure.Storage.Local (StorageError (..), orphans, storageIO)
import Infrastructure.Store.Initialize
    ( initializeBook
    , initializeBookWith
    , recoverBookKeys
    , rotateBookKeys
    )
import Infrastructure.Store.Manifest (Manifest (..), RollbackSign (..))
import Infrastructure.Store.Migration (migrateBook)
import Infrastructure.Store.Tx
    ( IntegrityProblem (..)
    , LoadReport (..)
    , LockOwner (..)
    , StoreError (..)
    , StoreReason (..)
    , StoredBook (..)
    , StoredTx (..)
    , appendKnown
    , eraseDeclared
    , loadBook
    , loadBookFull
    , loadLock
    , pendingErasures
    , storedHistory
    , storedTips
    , unlock
    )
import Infrastructure.Sync.Store (mergeIfPossible)
import Infrastructure.Timing (Stage (..), TimingSink, measure, newTimingSink)
import Query.EvidenceSearch (changedEvidence)
import Query.NetworkPulse (TrustCheck (..))

import Domain.Evidence qualified as E


data OpenBook = OpenBook {
    openedRoot :: FilePath
    , openedKeys :: KeyStore
    -- ^ この端末の鍵の置き場
    , openedPeer :: UUID
    -- ^ この端末（Manifest の持ち主）
    , openedActor :: Actor
    , openedPresence :: Maybe Presence
    -- ^ 承認を得る手段（6.25.5）。なければ、承認を求める操作は拒否のまま終わる
    , openedRepository :: Maybe (Id 'KBook)
    , openedTips :: [Id 'KTx]
    -- ^ 読み込んだ時点の末端。保存のときに変わっていないことを確かめる（E-STO-002）
    , openedHistory :: Map.Map (Id 'KTx) (TxDigest, Set.Set E.EvidenceId)
    , openedDiverged :: Bool
    , openedState :: BookState
    , openedTxHistory :: [(TxHeader, [DomainEvent])]
    -- ^ 正本の Tx 履歴（説明系の読み取りモデルが記録 Tx を刻むために使う。設計書 6.13）
    , openedAuthors :: Map.Map (Id 'KTx) UUID
    -- ^ Tx を作成した端末（変更履歴に示す。設計書 6.14.2）
    , openedReport :: LoadReport
    -- ^ 読込の照合の結果（9.4.2）。問題があれば照会だけができる
    , openedChecks :: [TrustCheck]
    -- ^ 直前の読込・保存で行った確認（右下に流す）
    , openedTiming :: TimingSink
    -- ^ 処理時間の内訳の受け皿（設計書 11.7.3）。開き直しても同じものを使う
    , openedStored :: StoredBook
    -- ^ 読み込んで検証した正本。保存のときに正本が変わっていなければ読み直さない（設計書 12.4）
    }


data Failure
    = -- | ユースケースが拒否した（帳簿は変わらない）
      Refused AppError
    | -- | 保存できなかった（帳簿は変わらない）
      NotSaved StoreError
    | -- | 分岐したままの帳簿には書き込まない（E-STO-004）
      Diverged
    | -- | 承認を得られなかった（帳簿は変わらない。承認なしの確定へは切り替えない。AU5）
      Unapproved ApprovalFailure
    deriving stock (Eq, Show)


-- | 帳簿のフォルダを開く。Tx が一つもなければ、まだ作られていない帳簿として開く。
openBook :: KeyStore -> UUID -> Actor -> FilePath -> IO (Either StoreError OpenBook)
openBook keys peer actor root = do
    sink <- newTimingSink
    openBookWith sink keys peer actor root


-- | 開いている帳簿を開き直す。処理時間の受け皿と承認を得る手段は引き継ぐ。
reopenBook :: OpenBook -> IO (Either StoreError OpenBook)
reopenBook b =
    fmap (\opened -> opened {openedPresence = openedPresence b})
        <$> openBookWith (openedTiming b) (openedKeys b) (openedPeer b) (openedActor b) (openedRoot b)


openBookWith
    :: TimingSink -> KeyStore -> UUID -> Actor -> FilePath -> IO (Either StoreError OpenBook)
openBookWith sink keys peer actor root = do
    loaded <- measure sink Reading (loadBook keys root peer)
    -- 抹消を宣言した値がこの端末に残っていれば（宣言の直後・同期で宣言を受け取った・中断・バックアップからの復元）、
    -- 消してから開き直す（9.15.3）
    current <- case loaded of
        Right b
            | _ : _ <- pendingErasures b ->
                eraseDeclared keys root peer >>= either (pure . Left) (const (loadBook keys root peer))
        _ -> pure loaded
    pure (opened <$> current)
    where
        opened b =
            OpenBook
                root
                keys
                peer
                actor
                Nothing
                (storedBookId b)
                (storedTips b)
                ( Map.map
                    ( \tx ->
                        ( stxDigest tx
                        , Set.fromList [e | event <- bodyEvents (stxBody tx), Just e <- [changedEvidence event]]
                        )
                    )
                    (storedTxs b)
                )
                (any isDiverged (storedLineage b))
                (storedState b)
                (storedHistory b)
                (Map.map (bodyPeer . stxBody) (storedTxs b))
                (storedReport b)
                (trustChecks b)
                sink
                b


{- | まだ鍵のない帳簿のフォルダに、確かめた復旧コードで鍵を作り、開き直す（9.8.5）。
鍵があれば何もせずそのまま返す。
-}
prepareBook :: OpenBook -> RecoveryCode -> IO (Either StoreError OpenBook)
prepareBook b code = case openedRepository b of
    Just _ -> pure (Right b)
    Nothing -> do
        made <- initializeBookWith (openedKeys b) (openedRoot b) (openedPeer b) code
        either
            (pure . Left)
            (const (reopenBook b))
            made


-- | 読み込んだ正本について、確かめたこと・確かめられなかったこと（9.4.2・9.4.3・9.5.3）。Tx がなければ何もない。
trustChecks :: StoredBook -> [TrustCheck]
trustChecks b
    | Map.null (storedTxs b) = [LeftoversFound (length left) | not (null left)]
    | otherwise =
        ( case reportProblems report of
            [] ->
                ChainVerified (Map.size (storedTxs b))
                    : SignaturesVerified (Map.size (storedTxs b))
                    : [ManifestMatched (manifestSeq m) (Map.size (manifestTips m)) | Just (m, _) <- [storedManifest b]]
            problems -> [IntegrityBroken (length problems)]
        )
            <> [ case (reportRollback report, reportSeenLost report) of
                    (Just (OlderThanSeen now before), _) -> RollbackSuspected now before
                    (Just (DiffersFromSeen number), _) -> ReplacementSuspected number
                    (Nothing, True) -> RollbackUndetectable
                    (Nothing, False) -> NoRollback
               ]
            <> [PendingFound (length (reportPending report)) | not (null (reportPending report))]
            <> [UnreachableFound (length (reportUnreachable report)) | not (null (reportUnreachable report))]
            <> [LeftoversFound (length left) | not (null left)]
    where
        report = storedReport b
        left = reportLeftovers report


-- | アプリケーション層のユースケース。
type UseCase r = CommandEnv -> BookState -> Either AppError (Committed r)


-- | 確定する Tx と、承認・所有の証明の対象にした内容を決めたソルト（9.15.3）。まだ保存していない。
data Prepared r = Prepared SaltSeed (Committed r)


preparedTx :: Prepared r -> Committed r
preparedTx (Prepared _ committed) = committed


{- | ユースケースを実行し、確定した Tx を保存する。拒否・保存の失敗では帳簿もセッションも変わらない。
ponytail: 時間帯は端末のもの。帳簿の時間帯（IANA 名）への変換は時間帯データベースを入れるときに行う。
-}
runUseCase :: OpenBook -> UseCase r -> IO (Either Failure (OpenBook, r))
runUseCase session useCase = runExceptT do
    united <- ExceptT (first NotSaved <$> uniteBranches session)
    prepared <- ExceptT (prepareUseCase united useCase)
    ExceptT (saveCommitted united prepared)


{- | 同期で受け取ってまだ統合していない分岐があれば、記録する前に統合して開き直す（9.11.7）。
統合の順番を待つ間も記帳を断らない。競合があれば分岐のまま返す（記録は 'Diverged' で断る）。
-}
uniteBranches :: OpenBook -> IO (Either StoreError OpenBook)
uniteBranches session
    | openedDiverged session = runExceptT do
        conflict <- ExceptT (mergeIfPossible (openedKeys session) (openedRoot session) (openedPeer session))
        maybe (ExceptT (reopenBook session)) (const (pure session)) conflict
    | otherwise = pure (Right session)


{- | ユースケースを実行し、確定する Tx を返す。まだ保存しない（'saveCommitted' で保存する）。
相手の確認を待ってから保存する手続き（ペアリングの招待側、9.10.3）が使う。

承認がないという拒否（どの操作に要るかは 'Application.Command.Run' だけが決める）を受けたら、
承認を得て判断し直す（6.25.5）。
-}
prepareUseCase :: OpenBook -> UseCase r -> IO (Either Failure (Prepared r))
prepareUseCase session useCase = runExceptT do
    when (openedDiverged session) (throwError Diverged)
    env <- liftIO (commandEnvFor session)
    judged <- liftEither (judgeUnapproved session (useCase env (openedState session)))
    case judged of
        Settled committed -> (`Prepared` committed) <$> liftIO newSaltSeed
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
    when (openedDiverged session) (throwError Diverged)
    env <- liftIO (commandEnvFor session)
    judged <- liftEither (judgeUnapproved session (useCase env state))
    case judged of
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
    where
        state = openedState session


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
    when (openedDiverged session) (throwError Diverged)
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
    let
        events = toList (committedEvents draft)
        added = [(owner, new) | ActorEvent (CredentialAdded owner new) <- events]
        -- 対象は、署名して保存する形（抹消できる値はハッシュ。9.15.3）
        contentWith proofs =
            liftEither . first (const (Unapproved DraftChanged)) $
                signedBody . sealBody seed
                    <$> encodeTxBodyWithProofs
                        (\tx -> fst <$> Map.lookup tx (openedHistory session))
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
    where
        state = openedState session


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
    founder <- case openedRepository session of
        Just (Id repository)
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


{- | 確定した Tx を、承認・所有の証明に使った内容のまま保存する（6.25.2、9.15.3）。
保存の失敗では帳簿もセッションも変わらない。
-}
saveCommitted :: OpenBook -> Prepared r -> IO (Either Failure (OpenBook, r))
saveCommitted session (Prepared seed c) = do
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
                    openedTips = [txId (committedTx c)]
                    , openedHistory =
                        Map.insert
                            (txId (committedTx c))
                            (digest, Set.fromList [e | event <- toList (committedEvents c), Just e <- [changedEvidence event]])
                            (openedHistory session)
                    , openedState = committedState c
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


-- | 帳簿の検査（@owl check@）の結果：正本の Tx の数・末端の数・照合の結果。
data BookCheck = BookCheck {
    checkedTxs :: Int
    , checkedTips :: Int
    , checkedReport :: LoadReport
    , checkedOrphans :: Either StorageError [(E.EvidenceId, E.ArtifactId)]
    }
    deriving stock (Eq, Show)


-- | 正本をすべて読み込み、照合・線形化・再生する（9.6）。読めなければ 'StoreError'。
checkBook :: KeyStore -> UUID -> FilePath -> IO (Either StoreError BookCheck)
checkBook keys peer root =
    loadBookFull keys root peer >>= \case
        Left err -> pure (Left err)
        Right b -> do
            files <- storageIO (orphans (root </> "originals") (bookEvidence (storedState b)))
            pure (Right (BookCheck (Map.size (storedTxs b)) (length (storedTips b)) (storedReport b) files))


-- | 中断で残ったロックを解除する（@owl unlock --force@）。解除したロックの保持者を返す。
unlockBook :: FilePath -> IO (Either StoreError (Maybe LockOwner))
unlockBook = unlock
