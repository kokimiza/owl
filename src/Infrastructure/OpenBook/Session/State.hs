-- | 開いた帳簿と、開き方。
module Infrastructure.OpenBook.Session.State
    ( OpenBook (..)
    , Failure (..)
    , openBook
    , reopenBook
    , openBookWith
    , prepareBook
    , trustChecks
    )
where

import Data.UUID.Types (UUID)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Application.Command.Error (AppError (..))
import Domain.Book (BookState, TxHeader (..))
import Domain.Book.Transaction (isDiverged)
import Domain.Event (DomainEvent (..))
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Digest (TxDigest)
import Domain.Shared.Id (Id (..), Kind (..))
import Infrastructure.Codec (TxBody (..))
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.Crypto.Recovery (RecoveryCode)
import Infrastructure.Presence (ApprovalFailure (..), Presence (..))
import Infrastructure.Store.Initialize (initializeBookWith)
import Infrastructure.Store.Manifest (Manifest (..), RollbackSign (..))
import Infrastructure.Store.Tx
    ( LoadReport (..)
    , StoreError (..)
    , StoredBook (..)
    , StoredTx (..)
    , eraseDeclared
    , loadBook
    , pendingErasures
    , storedHistory
    , storedTips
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
