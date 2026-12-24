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
    , openBook
    , reopenBook
    , KeyStore
    , osKeyStore
    , runUseCase
    , prepareUseCase
    , commandEnvFor
    , saveCommitted
    , saveCommittedWith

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
    , confirmWord
    , displayRecoveryCode
    , readRecoveryCode
    , recoverBookKeys
    , rotateBookKeys
    )
where

import Data.Foldable (toList)
import Data.Time.Clock (getCurrentTime)
import Data.Time.LocalTime (getTimeZone)
import Data.UUID.Types (UUID)
import System.FilePath ((</>))

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Application.Command.Env (CommandEnv (..), Committed (..), mkIdSupply)
import Application.Command.Error (AppError)
import Domain.Book (BookState, TxHeader (..), bookEvidence, bookMembership)
import Domain.Book.Transaction (isDiverged)
import Domain.Event (DomainEvent)
import Domain.Membership (membershipOrganization)
import Domain.Shared.Actor (Actor)
import Domain.Shared.Digest (TxDigest, digestHex, sha256)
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
import Infrastructure.Codec (TxBody (..))
import Infrastructure.Codec.Redactable (SaltSeed, newSaltSeed)
import Infrastructure.Crypto.KeyStore (KeyStore, osKeyStore)
import Infrastructure.Crypto.Recovery
    ( RecoveryCode
    , confirmWord
    , displayRecoveryCode
    , newRecoveryCode
    , readRecoveryCode
    , recoveryWords
    )
import Infrastructure.IdGen (newIdSupply)
import Infrastructure.Membership (founderOf)
import Infrastructure.Storage.Local (StorageError (..), orphans, storageIO)
import Infrastructure.Store.Initialize
    ( initializeBook
    , initializeBookWith
    , recoverBookKeys
    , rotateBookKeys
    )
import Infrastructure.Store.Manifest (Manifest (..))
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
    deriving stock (Eq, Show)


-- | 帳簿のフォルダを開く。Tx が一つもなければ、まだ作られていない帳簿として開く。
openBook :: KeyStore -> UUID -> Actor -> FilePath -> IO (Either StoreError OpenBook)
openBook keys peer actor root = do
    sink <- newTimingSink
    openBookWith sink keys peer actor root


-- | 開いている帳簿を開き直す。処理時間の受け皿は引き継ぐ。
reopenBook :: OpenBook -> IO (Either StoreError OpenBook)
reopenBook b = openBookWith (openedTiming b) (openedKeys b) (openedPeer b) (openedActor b) (openedRoot b)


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
                    (Just (now, before), _) -> RollbackSuspected now before
                    (Nothing, True) -> RollbackUndetectable
                    (Nothing, False) -> NoRollback
               ]
            <> [PendingFound (length (reportPending report)) | not (null (reportPending report))]
            <> [UnreachableFound (length (reportUnreachable report)) | not (null (reportUnreachable report))]
            <> [LeftoversFound (length left) | not (null left)]
    where
        report = storedReport b
        left = reportLeftovers report


{- | ユースケースを実行し、確定した Tx を保存する。拒否・保存の失敗では帳簿もセッションも変わらない。
ponytail: 時間帯は端末のもの。帳簿の時間帯（IANA 名）への変換は時間帯データベースを入れるときに行う。
-}
runUseCase
    :: OpenBook
    -> (CommandEnv -> BookState -> Either AppError (Committed r))
    -> IO (Either Failure (OpenBook, r))
runUseCase session useCase =
    prepareUseCase session useCase >>= either (pure . Left) (saveCommitted session)


{- | ユースケースを実行し、確定する Tx を返す。まだ保存しない（'saveCommitted' で保存する）。
相手の確認を待ってから保存する手続き（ペアリングの招待側、9.10.3）が使う。
-}
prepareUseCase
    :: OpenBook
    -> (CommandEnv -> BookState -> Either AppError (Committed r))
    -> IO (Either Failure (Committed r))
prepareUseCase session useCase
    | openedDiverged session = pure (Left Diverged)
    | otherwise = do
        env <- commandEnvFor session
        pure (either (Left . Refused) Right (useCase env (openedState session)))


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


-- | 確定した Tx を保存する。保存の失敗では帳簿もセッションも変わらない。
saveCommitted :: OpenBook -> Committed r -> IO (Either Failure (OpenBook, r))
saveCommitted session c = newSaltSeed >>= \seed -> saveCommittedWith seed session c


-- | 承認・所有の証明に使った内容（'SaltSeed' で決まる）のまま保存する（6.25.2、9.15.3）。
saveCommittedWith :: SaltSeed -> OpenBook -> Committed r -> IO (Either Failure (OpenBook, r))
saveCommittedWith seed session c = do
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
                    , -- 中断で残っていた Tx も、新しい Manifest に含めた
                      openedReport = (openedReport session) {reportPending = []}
                    , openedChecks = [TxSealed number (T.take 12 (digestHex digest))]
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
