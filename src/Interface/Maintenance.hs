{- | 画面を開かないサブコマンドの実行（@owl check@・@unlock@・@backup@・@restore@）：基盤層の操作を呼び、
結果を利用者が選んだ言語で示して、終了コード（11.6）を返す。業務規則を持たない。
-}
module Interface.Maintenance
    ( runMaintenance
    , runService
    , runExploration
    , runPeerCommand
    , runEvidenceFetch
    , runDiagnosis
    , Environment (..)
    , Component (..)
    )
where

import Control.Exception (bracket_)
import Data.Foldable (traverse_)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Time.Clock (getCurrentTime)
import Data.UUID.Types (UUID)
import System.Directory (createDirectoryIfMissing)
import System.Exit (ExitCode (..))
import System.IO (hFlush, hIsTerminalDevice, isEOF, stderr, stdin, stdout)
import Text.Read (readMaybe)

import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import System.Console.ANSI qualified as ANSI

import Application.Command.Book.CreateBook (createBook)
import Application.Port.Book.CreateBook (CreateBookRequest (..))
import Application.Port.Resolve.Input (OfficeRequest (..))
import Domain.Book.Settings (EntityKind (SoleProprietor))
import Domain.Period.FiscalYear (usualYearEnd)
import Domain.Shared.Actor (declaredUser)
import Infrastructure.OpenBook
import Interface.Catalog.Cli.Actor (setupLaterText)
import Interface.Catalog.Cli.Maintenance
import Interface.Catalog.Language (Language)
import Interface.Catalog.Token
    ( defaultCurrency
    , defaultTimeZone
    )
import Interface.Cli (Invocation (..), PeerAction, Subject)
import Interface.Controller.Actor.Manage (runActors, runSignIn, runSignOut, runWhoAmI)
import Interface.Controller.Actor.Setup (Setup (..), askSetup, setupActor)
import Interface.Controller.Book.Doctor (Environment (..), runDoctor)
import Interface.Controller.Book.Listing (runListing)
import Interface.Controller.Book.Operate (runOperation)
import Interface.Controller.Book.Recovery (confirmHidden)
import Interface.Controller.Book.Status (runStatus)
import Interface.Controller.Contract.Manage (runContracts)
import Interface.Controller.Deadline.Manage (runDeadlines)
import Interface.Controller.Evidence.Fetch (runFetchEvidence)
import Interface.Controller.Evidence.Originals (runOriginals)
import Interface.Controller.Export.Export (runExport)
import Interface.Controller.History.Manage (runHistory)
import Interface.Controller.History.RedactValues (runRedaction)
import Interface.Controller.Peer.Keys (runRecovery, runRotation)
import Interface.Controller.Peer.Membership (runPeers)
import Interface.Controller.Sandbox.Manage (runSandbox)
import Interface.Controller.Search.Explore (Explorer, runExplore)
import Interface.Controller.Sync.Service
    ( runServe
    , runSyncConflicts
    , runSyncQuarantine
    , runSyncResolve
    , runSyncStart
    , runSyncStatus
    , runSyncStop
    )
import Interface.Controller.Traceability.Explain (runExplain)
import Interface.Preferences (loadLanguage)
import Interface.Presenter.Book.Check (presentCheck)
import Interface.Presenter.Book.Doctor (Component (..))
import Interface.Presenter.Book.Maintenance
import Interface.Presenter.Failure (plainLabels, presentFailure)
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Interface.Presenter.Peer.Membership (presentPeerError)
import Query.SyncView (SyncView)


-- | 同期のプロセスの本体を、@serve@ で終わるまで動かす。
runService :: ((SyncView -> IO ()) -> IO (Either SyncFailure ())) -> IO ExitCode
runService serve = do
    lang <- loadLanguage
    runServe lang serve >>= report


-- | 探索検索（@owl explore@）を、起動の組み立てが渡した探索検索の部品で行う。
runExploration :: KeyStore -> UUID -> FilePath -> Text -> Int -> Explorer -> IO ExitCode
runExploration keys peer book text limit explore = do
    lang <- loadLanguage
    runExplore lang keys peer book text limit explore >>= report


-- | 端末の登録・失効・ペアリング（@owl peer@）。hushway の場所は起動の組み立てが渡す。
runPeerCommand :: FilePath -> Subject -> KeyStore -> UUID -> FilePath -> PeerAction -> IO ExitCode
runPeerCommand exe subject keys peer book action = do
    lang <- loadLanguage
    runPeers lang subject exe keys peer book action >>= report


-- | 原本の明示的な取得（@owl evidence fetch@）。hushway の場所は起動の組み立てが渡す。
runEvidenceFetch
    :: FilePath
    -> Subject
    -> KeyStore
    -> UUID
    -> FilePath
    -> Maybe FilePath
    -> Text
    -> Maybe Text
    -> [Text]
    -> IO ExitCode
runEvidenceFetch exe subject keys peer book disk evidence from dials = do
    lang <- loadLanguage
    runFetchEvidence lang subject exe keys peer book disk evidence from dials >>= report


-- | この端末（@peer@、鍵の置き場 @keys@）として実行する。画面を開く起動（'OpenTui'）と同期のプロセスの本体（'ServeBook'、'runService'）は何もせず成功を返す。
runMaintenance :: FilePath -> Subject -> KeyStore -> UUID -> Invocation -> IO ExitCode
runMaintenance exe subject keys peer invocation = do
    lang <- loadLanguage
    now <- getCurrentTime
    outcome <- case invocation of
        OpenTui _ -> pure Nothing
        ShowHelp -> pure Nothing
        ServeBook _ -> pure Nothing
        StartSync service -> Just <$> runSyncStart lang service
        StopSync book -> Just <$> runSyncStop lang book
        ShowSync book -> Just <$> runSyncStatus lang keys peer book
        SyncConflicts book -> Just <$> runSyncConflicts lang keys peer book
        ResolveSync book keep reason -> Just <$> runSyncResolve lang subject keys peer book keep reason
        SyncQuarantine book discard force -> Just <$> runSyncQuarantine lang book discard force
        FetchEvidence {} -> pure Nothing
        ExploreBook {} -> pure Nothing
        ExplainBook book action -> Just <$> runExplain lang keys peer book action
        HistoryBook book action -> Just <$> runHistory lang subject keys peer book action
        Sandboxes book action -> Just <$> runSandbox lang keys peer book action
        RedactBook book action -> Just <$> runRedaction lang subject keys peer book action
        ReadBook book wanted -> Just <$> runListing lang keys peer book wanted
        StatusBook book period -> Just <$> runStatus lang keys peer book period
        DoctorBook _ -> pure Nothing
        ExportBook book action -> Just <$> runExport lang keys peer book action
        Contracts book action -> Just <$> runContracts lang subject keys peer book action
        Deadlines book action -> Just <$> runDeadlines lang subject keys peer book action
        Operate book operation -> Just <$> runOperation lang subject keys peer book operation
        Peers {} -> pure Nothing
        Actors book action -> Just <$> runActors lang subject keys peer book action
        SignInBook book actor -> Just <$> runSignIn lang keys peer book actor
        SignOutBook book -> Just <$> runSignOut lang keys peer book
        WhoAmIBook book -> Just <$> runWhoAmI lang keys peer book
        InitBook book options -> Just <$> initBook lang keys peer book options
        MigrateBook book dry -> Just <$> runMigration lang keys peer book dry
        RecoverBook book reset -> Just <$> runRecovery lang keys peer book reset
        RotateKeysBook book -> Just <$> runRotation lang subject keys peer book
        Originals book disk action -> Just <$> runOriginals lang subject exe keys peer book disk action
        CheckBook book -> Just . presentCheck lang <$> checkBook keys peer now book
        UnlockBook book -> Just . presentUnlock lang <$> unlockBook book
        BackupBook book dest -> Just . presentBackup lang <$> backupBook keys book peer dest now
        VerifyBackup path -> Just . presentVerify lang <$> verifyBackup path
        RestoreBook from to -> Just . presentRestore lang <$> restoreBook keys from to peer
    maybe (pure ExitSuccess) report outcome


-- | 結果の知らせを示し、終了コードにする。

{- | 環境の診断（@owl doctor@）。端末の ID が読めなくても診断できるよう、起動の組み立てが調べた環境を受け取る
（'runMaintenance' は端末の ID を読めた後にしか呼ばれない）。
-}
runDiagnosis :: KeyStore -> Environment -> FilePath -> IO ExitCode
runDiagnosis keys env root = do
    lang <- loadLanguage
    report =<< runDoctor lang keys env root


report :: Outcome -> IO ExitCode
report (Outcome notice code) = do
    traverse_
        (TIO.hPutStrLn (if noticeTone notice == Succeeded then stdout else stderr))
        (noticeLines notice)
    pure (if code == 0 then ExitSuccess else ExitFailure code)


initBook :: Language -> KeyStore -> UUID -> FilePath -> [(String, String)] -> IO Outcome
initBook lang keys peer root options = case request of
    Nothing -> pure (failed (initMissingOptionsText lang))
    Just input -> do
        terminal <- (&&) <$> hIsTerminalDevice stdin <*> hIsTerminalDevice stderr
        if not terminal
            then pure (failed (terminalRequiredConfirmText lang))
            else do
                createDirectoryIfMissing True root
                code <- newRecoveryCode
                confirmed <- confirmRecovery lang code
                if not confirmed
                    then
                        pure (Outcome (presentFailure lang plainLabels (NotSaved (StoreFailed RecoveryCodeNotConfirmed))) 1)
                    else
                        openBook keys peer (declaredUser (cbEntityName input)) root >>= \case
                            Left e -> pure (Outcome (presentFailure lang plainLabels (NotSaved e)) 1)
                            Right blank ->
                                prepareBook blank code >>= \case
                                    Left e -> pure (Outcome (presentFailure lang plainLabels (NotSaved e)) 1)
                                    Right opened ->
                                        runUseCase opened (\env state -> createBook env state input) >>= \case
                                            Left _ -> pure (failed (createBookFailedText lang))
                                            Right (created, _) -> introduce created
    where
        -- 最初の利用者を続けて登録する（6.25.8）。帳簿はもうできているので、ここで止まっても終了コードは 0 とし、
        -- できなかったことと、後から続ける方法を示す
        introduce created =
            askSetup lang ask >>= \case
                Nothing -> pure (made [setupLaterText lang])
                Just wanted ->
                    ensureOrganization created >>= \case
                        Left problem -> pure (made (noticeLines (outcomeNotice (presentPeerError lang problem))))
                        Right organized -> do
                            Outcome notice code <- setupActor lang organized wanted
                            pure (made (noticeLines notice <> [setupLaterText lang | code /= 0 || not (setupPasskey wanted)]))
        made more = Outcome (Notice Succeeded (bookCreatedText lang : more)) 0
        ask question = do
            TIO.hPutStrLn stderr question
            hFlush stderr
            ended <- isEOF
            if ended then pure T.empty else TIO.getLine
        field key = T.pack <$> lookup key options
        request = do
            name <- field "--name"
            entity <- field "--entity"
            start <- lookup "--fy-start" options >>= readMaybe
            office <- field "--office-name"
            address <- field "--office-address"
            openedOn <- lookup "--office-opened-on" options >>= readMaybe
            pure
                ( CreateBookRequest
                    name
                    entity
                    SoleProprietor
                    defaultCurrency
                    defaultTimeZone
                    start
                    (usualYearEnd start)
                    (OfficeRequest office Nothing address openedOn)
                )
        failed message = Outcome (Notice Failed [message]) 1


{- | 復旧コードを書き留めたことの確かめ（9.8.5）。語は端末の別の画面（代替画面）に示し、隠してから尋ねる。
代替画面の中身は、閉じた後のさかのぼり表示にも残らない。
-}
confirmRecovery :: Language -> RecoveryCode -> IO Bool
confirmRecovery lang code = do
    hideable <- ANSI.hNowSupportsANSI stderr
    let
        present
            | hideable =
                bracket_
                    (ANSI.hUseAlternateScreenBuffer stderr >> wipe)
                    (wipe >> ANSI.hUseNormalScreenBuffer stderr)
                    written
            | otherwise = tell (recoveryCannotHideText lang) >> written
        written = do
            tell (recoveryWriteDownText lang)
            displayRecoveryCode stderr code
            tell mempty
            tell (recoveryHideText lang)
            isJust <$> answer
        question check = do
            tell (recoveryConfirmPromptText lang check)
            answer >>= maybe (pure Nothing) (\first -> fmap (first,) <$> answer)
    confirmHidden present question (tell (recoveryRetryText lang) >> isJust <$> answer) code
    where
        -- 代替画面を持たない端末でも、見えている語は消す
        wipe = ANSI.hClearScreen stderr >> ANSI.hSetCursorPosition stderr 0 0 >> hFlush stderr
        tell line = TIO.hPutStrLn stderr line >> hFlush stderr
        answer = do
            ended <- isEOF
            if ended then pure Nothing else Just . TE.encodeUtf8 . T.strip <$> TIO.getLine


runMigration :: Language -> KeyStore -> UUID -> FilePath -> Bool -> IO Outcome
runMigration lang keys peer root dry = do
    terminal <- (&&) <$> hIsTerminalDevice stdin <*> hIsTerminalDevice stderr
    if dry || terminal
        then
            migrateBook keys root peer dry (confirmRecovery lang) >>= \case
                Left e -> pure (Outcome (presentFailure lang plainLabels (NotSaved e)) 1)
                Right count ->
                    pure
                        ( Outcome
                            ( Notice
                                Succeeded
                                [(if dry then migrationCheckedText else migrationDoneText) lang count]
                            )
                            0
                        )
        else pure (Outcome (Notice Failed [terminalRequiredConfirmText lang]) 1)
