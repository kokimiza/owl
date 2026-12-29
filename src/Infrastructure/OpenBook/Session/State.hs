-- | 開いた帳簿と、開き方。
module Infrastructure.OpenBook.Session.State
    ( OpenBook (..)
    , BookSource (..)
    , Failure (..)
    , openBook
    , openBookWith
    , trustChecks
    )
where

import Data.UUID.Types (UUID)
import System.FilePath ((</>))

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Application.Command.Error (AppError (..))
import Domain.Book (BookState, TxHeader (..))
import Domain.Book.Transaction (isDiverged)
import Domain.Event (DomainEvent (..))
import Domain.Sandbox (SandboxBook, SandboxError)
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Digest (TxDigest)
import Domain.Shared.Id (Id (..), Kind (..))
import Infrastructure.Codec (TxBody (..))
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.Crypto.Recovery (RecoveryCode)
import Infrastructure.Lineage.Application (txOf)
import Infrastructure.Lineage.Chronicle (Chronicle (..))
import Infrastructure.Lineage.Recording (Notice, OpenLineage)
import Infrastructure.Lineage.RecoveryKey (RecoveryKey)
import Infrastructure.OpenBook.Session.Lineage (lineageIn, noticeChecks)
import Infrastructure.Presence (ApprovalFailure (..), Presence (..))
import Infrastructure.Storage.Local (clearIncomingOriginals)
import Infrastructure.Store.Manifest (Manifest (..), RollbackSign (..))
import Infrastructure.Store.Tx
    ( LoadReport (..)
    , StoreError (..)
    , StoredBook (..)
    , StoredTx (..)
    , eraseDeclared
    , loadBook
    , readyErasures
    , storedHistory
    , storedTips
    )
import Infrastructure.Timing (Stage (..), TimingSink, measure, newTimingSink)
import Query.NetworkPulse (TrustCheck (..))


-- | 開いている帳簿が正本か、仮想帳簿か（6.24.8）。
data BookSource
    = Canonical
    | -- | 正本の時点を起点にした試算用の帳簿。記録は正本に書かない（MG16）
      InSandbox SandboxBook
    deriving stock (Eq, Show)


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
    , openedHistory :: Map.Map (Id 'KTx) TxDigest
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
    , openedSource :: BookSource
    , openedLineage :: Maybe OpenLineage
    -- ^ eyrie の記録。識別と記録のフォルダがあり、開けたときだけ入る
    , openedChronicle :: Maybe Chronicle
    -- ^ eyrie の記録から読んだ、画面と問い合わせが読む形の帳簿
    , openedNotices :: [Notice]
    -- ^ 記録を開く・書く・受け取るたびの注意。画面に出す
    , openedSandboxLineage :: Maybe OpenLineage
    -- ^ 仮想帳簿の記録。正本とは別の記録として持つ（8.3節）。正本を開いている間はない
    , openedSandboxChronicle :: Maybe Chronicle
    , openedCanonicalView :: Maybe ([(TxHeader, [DomainEvent])], [Id 'KTx], BookState)
    -- ^ 仮想帳簿を使っている間の、正本の履歴・末端・状態（差分と古さの表示に使う）
    , openedFounding :: Maybe (RecoveryCode, RecoveryKey)
    -- ^ まだ記録のない帳簿を作るときの復旧コードと復旧の鍵。作成の記録を書いたら消す。画面やログに出さない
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
    | -- | 仮想帳簿ではできない（正本も仮想帳簿も変わらない。MG17）
      SandboxRefused SandboxError
    deriving stock (Eq, Show)


-- | 帳簿のフォルダを開く。Tx が一つもなければ、まだ作られていない帳簿として開く。
openBook :: KeyStore -> UUID -> Actor -> FilePath -> IO (Either StoreError OpenBook)
openBook keys peer actor root = do
    sink <- newTimingSink
    openBookWith sink keys peer actor root


openBookWith
    :: TimingSink -> KeyStore -> UUID -> Actor -> FilePath -> IO (Either StoreError OpenBook)
openBookWith sink keys peer actor root = do
    clearIncomingOriginals (root </> "originals")
    loaded <- measure sink Reading (loadBook keys root peer)
    -- 抹消を宣言した値のうち、消してよいものがこの端末に残っていれば（宣言の直後・同期で宣言や受け取りの証拠を受け取った・
    -- 中断・バックアップからの復元）、消してから開き直す（9.15.3、9.15.4）
    ready <- either (const (pure [])) (readyErasures keys root peer) loaded
    current <-
        if null ready
            then pure loaded
            else eraseDeclared keys root peer >>= either (pure . Left) (const (loadBook keys root peer))
    case current of
        Left failure -> pure (Left failure)
        Right stored -> do
            lineage <- lineageIn keys peer root (not (Map.null (storedTxs stored)))
            pure (opened <$> lineage <*> pure stored)
    where
        opened lineage b =
            OpenBook
                root
                keys
                peer
                actor
                Nothing
                (storedBookId b)
                ( maybe
                    (storedTips b)
                    (\(_, chronicle, _) -> map txOf (Set.toList (readUpTo chronicle)) <> beyond chronicle)
                    lineage
                )
                (maybe (Map.map stxDigest (storedTxs b)) (\(_, chronicle, _) -> txDigests chronicle) lineage)
                ( maybe
                    (any isDiverged (storedLineage b))
                    (\(_, chronicle, _) -> not (null (beyond chronicle)))
                    lineage
                )
                (maybe (storedState b) (\(_, chronicle, _) -> chronicled chronicle) lineage)
                (maybe (storedHistory b) (\(_, chronicle, _) -> transcript chronicle) lineage)
                ( maybe
                    (Map.map (bodyPeer . stxBody) (storedTxs b))
                    (\(_, chronicle, _) -> Map.map (\(Id peerId) -> peerId) (writtenBy chronicle))
                    lineage
                )
                (storedReport b)
                (trustChecks b <> noticeChecks (maybe [] (\(_, _, notices) -> notices) lineage))
                sink
                b
                Canonical
                ((\(held, _, _) -> held) <$> lineage)
                ((\(_, chronicle, _) -> chronicle) <$> lineage)
                (maybe [] (\(_, _, notices) -> notices) lineage)
                Nothing
                Nothing
                Nothing
                Nothing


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
