{- | 仮想帳簿の作成・一覧・切り替え・差分・破棄（@owl sandbox@、設計書 6.24.8・11.2、FR-MGT-008）。

どの操作も正本を変えない。使っている仮想帳簿があっても、起点と差分は正本に対して求める。
-}
module Interface.Controller.Sandbox.Manage (runSandbox) where

import Control.Monad.Except (ExceptT (..), runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Time.LocalTime (getZonedTime, zonedTimeZone)
import Data.UUID.Types (UUID)

import Data.Text qualified as T

import Domain.Book (bookTransactionIds)
import Domain.Management.Tags (SandboxId)
import Domain.Sandbox (sandboxId, sandboxName)
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Id (displayId)
import Domain.Shared.IdResolution (ResolutionResult (..), displayIdAmong, resolveId)
import Infrastructure.OpenBook
import Interface.Catalog.Cli.Sandbox (sandboxText)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Token (defaultActorName)
import Interface.Cli (SandboxAction (..))
import Interface.Controller.Sandbox.Working (bannerOf)
import Interface.Presenter.Actor.Subject (subjectText)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Failure (plainLabels, presentFailure)
import Interface.Presenter.History.Diff (presentDiff)
import Interface.Presenter.History.Log (logFormat, presentReferenceError)
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Interface.Presenter.Sandbox.Manage
import Query.ActorView (subjectView)
import Query.History (RecordedAt (..))
import Query.Log (mentionedIds)
import Query.Reference (resolveReference)
import Query.SandboxView (SandboxView (..))

import Interface.Catalog.Cli.Sandbox qualified as Say


runSandbox :: Language -> KeyStore -> UUID -> FilePath -> SandboxAction -> IO Outcome
runSandbox lang keys peer root action = either id id <$> runExceptT (run lang keys peer root action)


type Step = ExceptT Outcome IO


run :: Language -> KeyStore -> UUID -> FilePath -> SandboxAction -> Step Outcome
run lang keys peer root = \case
    -- 正本を読めないときや、切り替えの記録が壊れているときも、正本には戻せるようにする
    LeaveSandboxAction -> do
        selected <- either (const True) (not . isNothing) <$> liftIO (openedSelection root)
        saving (leaveSandbox root)
        pure (done [say (if selected then Say.LeftSandbox else Say.AlreadyBook)])
    NewSandboxAction name from -> do
        book <- opened
        zone <- zonedTimeZone <$> liftIO getZonedTime
        let
            known = bookTransactionIds (openedState book)
        base <- case from of
            Nothing -> case openedTips book of
                [tip] -> pure tip
                _ -> throwError (failed [say Say.Diverged])
            Just wanted ->
                case resolveReference zone (openedTxHistory book) wanted of
                    Left e -> throwError (failed [presentReferenceError lang known e])
                    Right (AtTime _) -> throwError (failed [say (Say.BaseNotTx wanted)])
                    Right (AtTransaction tx) -> pure tx
        sandbox <- withExceptT refused (ExceptT (createSandboxBook book name base))
        pure
            (done (presentCreated lang (sandboxId sandbox) (sandboxName sandbox) (displayIdAmong known base)))
    ListSandboxesAction -> do
        book <- opened
        selected <- saving (openedSelection root)
        found <- saving (listSandboxes book)
        pure
            ( done
                ( presentRows
                    lang
                    [ SandboxRow (selected == Just i) i (either (const Nothing) openedSandboxView sandbox)
                    | (i, sandbox) <- found
                    ]
                )
            )
    SwitchSandboxAction wanted -> do
        book <- opened
        (i, _) <- find book wanted
        sandbox <- saving (selectSandbox book i)
        pure
            ( done
                (presentSwitched lang i (maybe T.empty viewName (openedSandboxView sandbox)) : bannerOf lang sandbox)
            )
    DiffSandboxAction wanted asOf -> do
        book <- opened
        sandbox <- case wanted of
            Just text -> find book text >>= saving . pure . snd
            Nothing -> do
                working <- saving (openWorkingBook keys peer (declaredUser defaultActorName) root)
                case openedSource working of
                    Canonical -> throwError (done [say Say.AlreadyBook])
                    InSandbox _ -> pure working
        zone <- zonedTimeZone <$> liftIO getZonedTime
        pure
            (done (bannerOf lang sandbox <> foldMap (differences zone sandbox) (sandboxViewAsOf asOf sandbox)))
    DiscardSandboxAction wanted -> do
        book <- opened
        (i, _) <- find book wanted
        saving (discardSandboxBook book i)
        pure (done [say (Say.Discarded (displayId i))])
    where
        say = sandboxText lang
        done shown = Outcome (Notice Succeeded shown) 0
        failed shown = Outcome (Notice Failed shown) 1
        refused e = Outcome (presentFailure lang plainLabels e) case e of
            NotSaved _ -> 4
            _ -> 1
        saving :: IO (Either StoreError a) -> Step a
        saving = withExceptT (refused . NotSaved) . ExceptT
        opened = do
            book <- saving (openBook keys peer (declaredUser defaultActorName) root)
            if isNothing (openedRepository book)
                then throwError (Outcome (Notice Failed [say Say.NoBook]) 4)
                else pure book
        -- ID（短縮形を含む）か、一つだけに付いた名前
        find :: OpenBook -> Text -> Step (SandboxId, Either StoreError OpenBook)
        find book wanted = do
            found <- saving (listSandboxes book)
            let
                nameOf = either (const Nothing) (fmap viewName . openedSandboxView)
                byId = case resolveId wanted (map fst found) of
                    Resolved i -> [i]
                    Ambiguous is -> is
                    _ -> []
            case [one | one@(i, sandbox) <- found, i `elem` byId || nameOf sandbox == Just wanted] of
                [one] -> pure one
                [] -> throwError (failed [say (Say.NotFound wanted)])
                _ -> throwError (failed [say (Say.Ambiguous wanted)])
        differences zone sandbox view =
            presentDiff
                lang
                ( logFormat
                    zone
                    known
                    (mentionedIds (openedTxHistory sandbox))
                    (subjectText lang . subjectView (openedState sandbox))
                )
                (say Say.BookSide)
                (Just (say (Say.SandboxSide (viewName view))))
                (foldMap T.show (viewAsOf view))
                (viewDiff view)
            where
                known = viewTips view <> bookTransactionIds (openedState sandbox)
