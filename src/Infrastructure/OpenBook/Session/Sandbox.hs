{- | 仮想帳簿の開き方と操作（設計書 6.24.8、MG16・MG17）。

正本と仮想帳簿は 'openedSource' で区別する。仮想帳簿として開いた帳簿への記録は、仮想帳簿にだけ保存する
（'Infrastructure.OpenBook.Session.UseCase' の @runUseCase@）。正本に書く手続きは、仮想帳簿を渡されたら断る。
-}
module Infrastructure.OpenBook.Session.Sandbox
    ( openWorkingBook
    , reopenBook
    , prepareBook
    , enterSandbox
    , sandboxRecorded
    , openedSandboxView
    , sandboxViewAsOf
    , createSandboxBook
    , listSandboxes
    , selectSandbox
    , leaveSandbox
    , discardSandboxBook
    , openedSelection
    , asCanonical
    , backInto
    )
where

import Control.Monad (void)
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.Clock (getCurrentTime)
import Data.UUID.Types (UUID)
import System.Directory (doesDirectoryExist, doesFileExist)

import Data.Map.Strict qualified as Map

import Domain.Book (BookState, TxHeader (..), bookMembership)
import Domain.Book.TxHistory (replayUpTo)
import Domain.Event (DomainEvent (..))
import Domain.Management.Tags (SandboxId)
import Domain.Membership (membershipOrganization)
import Domain.Sandbox
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Digest (TxDigest)
import Domain.Shared.Id (Id (..), Kind (..))
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.Crypto.Recovery (RecoveryCode)
import Infrastructure.IdGen (generateId)
import Infrastructure.Lineage.RecoveryKey (newRecoveryKey)
import Infrastructure.Lineage.Sandbox
import Infrastructure.Membership (ensurePeerKeys)
import Infrastructure.OpenBook.Session.Lineage (recordFolder)
import Infrastructure.OpenBook.Session.State
import Infrastructure.Store.Identity (identityFile, saveIdentity)
import Infrastructure.Store.Layout.Failure (StoreReason (..))
import Infrastructure.Store.Tx
    ( StoreError (..)
    , StoredBook (..)
    , storedHistory
    , storedTips
    , unreadableHistory
    )
import Query.SandboxView (SandboxView, sandboxView)


{- | 利用者が使っている帳簿を開く：仮想帳簿に切り替えていれば仮想帳簿、そうでなければ正本。
切り替えの記録や仮想帳簿を読めなければ、正本を開かずに断る（正本に書くつもりのない記録を、正本に書かない）。
-}
openWorkingBook :: KeyStore -> UUID -> Actor -> FilePath -> IO (Either StoreError OpenBook)
openWorkingBook keys peer actor root = runExceptT do
    selected <- ExceptT (loadSelection root)
    canonical <- ExceptT (openBook keys peer actor root)
    maybe (pure canonical) (ExceptT . enterSandbox canonical) selected


-- | 開いている帳簿を、同じ仮想帳簿か正本のまま開き直す。処理時間の受け皿と承認を得る手段は引き継ぐ。
reopenBook :: OpenBook -> IO (Either StoreError OpenBook)
reopenBook b = runExceptT do
    canonical <-
        ExceptT (openBookWith (openedTiming b) (openedKeys b) (openedPeer b) (openedActor b) (openedRoot b))
    let
        continued = canonical {openedPresence = openedPresence b}
    case openedSource b of
        Canonical -> pure continued
        InSandbox sandbox -> ExceptT (enterSandbox continued (sandboxId sandbox))


{- | まだ鍵のない帳簿のフォルダに、確かめた復旧コードで鍵を作り、開き直す（9.8.5）。
鍵があれば何もせずそのまま返す。
-}
prepareBook :: OpenBook -> RecoveryCode -> IO (Either StoreError OpenBook)
prepareBook b code = case openedRepository b of
    Just _ -> pure (Right b)
    Nothing -> runExceptT do
        -- 開いた後に帳簿が作られていたら、新しい鍵で上書きしない
        identity <- liftIO (doesFileExist (identityFile (openedRoot b)))
        record <- liftIO (doesDirectoryExist (recordFolder (openedRoot b)))
        if identity || record
            then throwError (BookExists (openedRoot b))
            else pure ()
        book <- liftIO generateId
        let
            Id repository = book
        ensured <- liftIO (ensurePeerKeys (openedKeys b) repository (openedPeer b))
        case ensured of
            Left _ -> throwError (StoreFailed KeyStoreUnavailableReason)
            Right _ -> pure ()
        liftIO (saveIdentity (openedRoot b) book)
        recovery <- liftIO newRecoveryKey
        reopened <- ExceptT (reopenBook b)
        pure reopened {openedFounding = Just (code, recovery)}


-- | 開いた正本から、その仮想帳簿を開く。
enterSandbox :: OpenBook -> SandboxId -> IO (Either StoreError OpenBook)
enterSandbox canonical i = runExceptT do
    book <- maybe (throwError (SandboxMissing i)) pure (openedRepository canonical)
    org <-
        maybe
            (throwError (SandboxMissing i))
            pure
            (membershipOrganization (bookMembership (openedState canonical)))
    stored <-
        ExceptT
            ( loadSandbox
                (openedKeys canonical)
                (openedRoot canonical)
                (openedPeer canonical)
                book
                org
                (`Map.lookup` openedHistory canonical)
                i
            )
    liftEither do
        let
            sandbox = storedSandbox stored
            history = sandboxHistory (openedTxHistory canonical) sandbox
        -- 起点の祖先と仮想帳簿の Tx だけを再生する。起点が今の正本そのものなら、再生済みの状態を使う
        state <-
            if null (sandboxTxs sandbox) && openedTips canonical == [sandboxBase sandbox]
                then Right (openedState canonical)
                else first unreadableHistory (replayUpTo history (sandboxHead sandbox))
        Right
            canonical {
                openedSource = InSandbox sandbox
                , openedTips = [sandboxHead sandbox]
                , openedHistory =
                    openedHistory canonical
                        <> Map.fromList
                            [ (txId header, digest)
                            | (header, _) <- sandboxTxs sandbox
                            , Just digest <- [Map.lookup (txId header) (storedSandboxDigests stored)]
                            ]
                , openedDiverged = False
                , openedState = state
                , openedTxHistory = history
                , openedAuthors =
                    openedAuthors canonical
                        <> Map.fromList [(txId header, openedPeer canonical) | (header, _) <- sandboxTxs sandbox]
                , openedCanonicalView =
                    Just (openedTxHistory canonical, openedTips canonical, openedState canonical)
                }


{- | 端末のセッション（サインイン・サインアウト）のために、正本を開く。セッションは端末の利用者のもので、
試算の内容ではないので、仮想帳簿を使っている間も正本に記録する（6.25.3）。
-}
asCanonical :: OpenBook -> IO (Either StoreError OpenBook)
asCanonical b = case openedSource b of
    Canonical -> pure (Right b)
    InSandbox _ -> reopenBook b {openedSource = Canonical}


-- | 'asCanonical' で開いた正本から、元（@b@）が仮想帳簿ならそこへ戻る。
backInto :: OpenBook -> OpenBook -> IO (Either StoreError OpenBook)
backInto b canonical = case openedSource b of
    Canonical -> pure (Right canonical)
    InSandbox sandbox -> enterSandbox canonical (sandboxId sandbox)


-- | 仮想帳簿に Tx を保存した後の帳簿（@sandbox@ は保存した Tx を含む）。
sandboxRecorded
    :: SandboxBook -> TxHeader -> TxDigest -> [DomainEvent] -> BookState -> OpenBook -> OpenBook
sandboxRecorded sandbox header digest events state b =
    b {
        openedSource = InSandbox sandbox
        , openedTips = [txId header]
        , openedHistory =
            Map.insert
                (txId header)
                digest
                (openedHistory b)
        , openedState = state
        , openedTxHistory = openedTxHistory b <> [(header, events)]
        , openedAuthors = Map.insert (txId header) (openedPeer b) (openedAuthors b)
        , openedChecks = []
        }


-- | 仮想帳簿として開いていれば、起点・正本との差分・古さ（MG17。どの出力にも付ける）。
openedSandboxView :: OpenBook -> Maybe SandboxView
openedSandboxView = sandboxViewAsOf Nothing


-- | 'openedSandboxView' の差分を、その会計日までの集計にする。
sandboxViewAsOf :: Maybe Day -> OpenBook -> Maybe SandboxView
sandboxViewAsOf asOf b = case openedSource b of
    Canonical -> Nothing
    InSandbox sandbox ->
        let
            (history, tips, state) = case openedCanonicalView b of
                Just view -> view
                Nothing ->
                    let
                        canonical = openedStored b
                    in
                        (storedHistory canonical, storedTips canonical, storedState canonical)
        in
            Just $
                sandboxView
                    asOf
                    (openedAuthors b)
                    history
                    tips
                    state
                    (openedState b)
                    sandbox


{- | 正本（@canonical@）の、指定した Tx を起点に仮想帳簿を作る。作るだけで、切り替えない。
名前がなければ 'Left' の中の規則の違反を返す。
-}
createSandboxBook :: OpenBook -> Text -> Id 'KTx -> IO (Either Failure SandboxBook)
createSandboxBook canonical name base = runExceptT do
    book <- maybe (throwError (SandboxRefused SandboxCanonicalOnly)) pure (openedRepository canonical)
    org <-
        maybe
            (throwError (SandboxRefused SandboxCanonicalOnly))
            pure
            (membershipOrganization (bookMembership (openedState canonical)))
    i <- liftIO generateId
    now <- liftIO getCurrentTime
    sandbox <- liftEither (first SandboxRefused (createSandbox i name base now))
    withExceptT NotSaved . ExceptT $
        appendSandbox
            (openedKeys canonical)
            (openedRoot canonical)
            (openedPeer canonical)
            book
            org
            sandbox
    pure sandbox


-- | この端末の仮想帳簿。読めないものは、理由と一緒に返す。
listSandboxes :: OpenBook -> IO (Either StoreError [(SandboxId, Either StoreError OpenBook)])
listSandboxes canonical = runExceptT do
    ids <- ExceptT (loadSandboxIds (openedRoot canonical))
    liftIO (traverse (\i -> (i,) <$> enterSandbox canonical i) ids)


-- | 仮想帳簿に切り替える。開けることを確かめてから切り替える。
selectSandbox :: OpenBook -> SandboxId -> IO (Either StoreError OpenBook)
selectSandbox canonical i = runExceptT do
    opened <- ExceptT (enterSandbox canonical i)
    ExceptT (saveSelection (openedRoot canonical) i)
    pure opened


-- | 正本に戻す。
leaveSandbox :: FilePath -> IO (Either StoreError ())
leaveSandbox = clearSelection


discardSandboxBook :: OpenBook -> SandboxId -> IO (Either StoreError ())
discardSandboxBook canonical = fmap void . discardSandbox (openedRoot canonical) (openedPeer canonical)


-- | 使っている仮想帳簿。
openedSelection :: FilePath -> IO (Either StoreError (Maybe SandboxId))
openedSelection = loadSelection
