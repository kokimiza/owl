module Interface.Controller.Evidence.Originals (runOriginals) where

import Control.Monad (when)
import Data.Either (isRight)
import Data.Foldable (toList)
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import Data.Time.Clock (getCurrentTime)
import Data.UUID.Types (UUID)
import System.Environment (lookupEnv)
import System.IO (hFlush, hIsTerminalDevice, stderr, stdin)

import Data.ByteArray qualified as BA
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.UUID.Types qualified as UUID

import Application.Command.Error (AppError (..))
import Application.Port.Evidence.RedactOriginal (RedactOriginalRequest (..))
import Application.Port.Resolve.Reference (displayEvidenceIn, resolveEvidence)
import Domain.Book (bookEvidence, bookStorage)
import Domain.Shared.Id (Id (..))
import Domain.Shared.IdResolution (ResolutionResult (..), displayIdAmong, resolveId)
import Domain.Shared.Money (functionalMoney)
import Infrastructure.OpenBook
import Interface.Catalog.Cli.Originals
import Interface.Catalog.Cli.Redaction (RedactionText (WaitingFileText), redactionText)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Token (yesNoTokens)
import Interface.Cli (OriginalAction (..), Subject)
import Interface.Controller.Subject (openBookAs)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Evidence.Search (presentOriginal)
import Interface.Presenter.Failure (plainLabels, presentFailure)
import Interface.Presenter.History.PendingRedaction (holdLines)
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Query.EvidenceSearch (searchEvidence)

import Domain.Evidence qualified as E
import Domain.Storage qualified as S


runOriginals
    :: Language
    -> Subject
    -> FilePath
    -- ^ hushway の実行ファイル（走査で使う）
    -> KeyStore
    -> UUID
    -> FilePath
    -> Maybe FilePath
    -> OriginalAction
    -> IO Outcome
runOriginals lang subject exe keys peer root directory action =
    openBookAs lang subject keys peer root >>= \case
        Left outcome -> pure outcome
        Right b
            | isNothing (openedRepository b) -> pure (failed [noBookText lang])
            | otherwise -> run b
    where
        failure err = Outcome (presentFailure lang plainLabels err) 4
        failed lines' = Outcome (Notice Failed lines') 4
        done lines' = Outcome (Notice Succeeded lines') 0
        problem = \case
            CommitFailed err -> failure err
            AlreadyRegistered (Id key) -> failed [alreadyAddedText lang, UUID.toText key]
            NoLocation -> failed [noLocationText lang]
            StorageProblem err -> failed [storageErrorText lang err, checkDiskText lang]
            KeyUnavailable -> failed [errKeyUnavailableText lang]
            BadStorageConfig -> failed [errStorageConfigText lang]
            InvalidPeriod -> failed [errInvalidPeriodText lang]
            OutputMismatch -> failed [errOutputMismatchText lang]
            ErasureSealProblem _ -> failed [errErasureSealText lang]
            ErasureLocationUnavailable _ -> failed [errErasureLocationUnavailableText lang]
        run b = case action of
            AddElectronic file kind day total name -> do
                let
                    fields =
                        E.noDocumentFields {
                            E.dfTransactionDate = Just day
                            , E.dfAmount = Just (functionalMoney total)
                            , E.dfCounterpartyName = Just name
                            }
                outcome <- importOriginal b disk file kind fields
                case outcome of
                    Left err -> pure (problem err)
                    Right (saved, e) -> do
                        let
                            evidence = bookEvidence (openedState saved)
                            shown = displayEvidenceIn evidence e
                        -- 標準出力は証憑の ID だけにする（スクリプトが受け取る）
                        when (isNothing (E.findEvidence e evidence >>= E.evidenceCounterparty)) $
                            TIO.hPutStrLn stderr (unlinkedCounterpartyText lang shown)
                        pure (done [shown])
            SearchElectronic query -> do
                let
                    ids = searchEvidence query state
                now <- getCurrentTime
                pure (done (count ids : concatMap (presentOriginal lang now state) ids))
            AddStorage kind dir -> do
                result <- registerDisk b kind dir
                pure (either problem (\(_, key) -> done [displayIdAmong (key : stores) key]) result)
            AddNas isNfs server share dir -> do
                result <-
                    registerNas
                        b
                        (if isNfs then Nfs else Smb)
                        server
                        share
                        dir
                pure (either problem (\(_, key) -> done [displayIdAmong (key : stores) key]) result)
            AddS3 endpoint region bucket prefix -> case mkS3Config endpoint region bucket prefix of
                Left _ -> pure (failed [errStorageConfigText lang])
                Right config -> do
                    keyId <- lookupEnv "OWL_S3_ACCESS_KEY_ID"
                    secret <- lookupEnv "OWL_S3_SECRET_ACCESS_KEY"
                    case (keyId, secret) of
                        (Just keyId', Just secret')
                            | not (null keyId') && not (null secret') -> do
                                result <-
                                    registerS3
                                        b
                                        config
                                        ( S3Credentials
                                            (T.pack keyId')
                                            (BA.convert (TE.encodeUtf8 (T.pack secret')))
                                        )
                                pure
                                    ( either
                                        problem
                                        (\(_, key) -> done [displayIdAmong (key : stores) key])
                                        result
                                    )
                        _ -> pure (failed [s3CredentialsMissingText lang])
            PutStorage evidence storage ->
                case (traverse (resolveEvidence (bookEvidence state)) evidence, traverse resolveStorage storage) of
                    (Right (Just e), Just (Just s)) -> do
                        result <- putOriginalToS3 b disk e s
                        pure (either problem (const (done [putDoneText lang])) result)
                    _ -> pure (failed [badReferenceText lang])
            RedactOriginalAction reference reason confirmed ->
                case resolveEvidence (bookEvidence state) reference of
                    Left problems -> pure (Outcome (presentFailure lang plainLabels (Refused (InvalidRequest problems))) 1)
                    Right key | Just evidence <- E.findEvidence key (bookEvidence state) -> do
                        result <- redactOriginalFile b disk confirmed evidence (RedactOriginalRequest reference reason)
                        pure (either refusal (presentRedaction key) result)
                    _ -> pure (failed [badReferenceText lang])
            ScanStorageAction storage force ->
                case traverse resolveStorage storage of
                    Just (Just s) -> do
                        result <- scanOriginals exe keys peer b s disk force
                        pure case result of
                            Left err -> problem err
                            Right report -> presentScan state report
                    _ -> pure (failed [badReferenceText lang])
            ListStorage ->
                pure
                    ( done
                        [ T.unwords
                            [ displayIdAmong stores (S.storageId p)
                            , providerText lang (S.providerType (S.storageInput p))
                            , T.unwords (map (operationText lang) (toList (S.capabilities (S.storageInput p))))
                            ]
                        | p <- providers
                        ]
                    )
            VerifyElectronic evidence storage -> case (traverse (resolveEvidence (bookEvidence state)) evidence, traverse resolveStorage storage) of
                (Right e, Just s) -> do
                    results <-
                        verifySelected
                            b
                            disk
                            e
                            s
                            (\(Id key) result -> TIO.hPutStrLn stderr (T.unwords [UUID.toText key, verifyResultText lang result]))
                    pure (either problem (reportVerification . snd) results)
                _ -> pure (failed [badReferenceText lang])
            ExportElectronic start end out -> do
                TIO.hPutStrLn stderr (T.unwords [confirmOriginalsText lang, T.show start, T.show end, T.pack out])
                hFlush stderr
                terminal <- hIsTerminalDevice stdin
                confirmed <-
                    if terminal then (== Just True) . (`lookup` yesNoTokens) . T.strip <$> TIO.getLine else pure False
                if not confirmed
                    then pure (failed [cancelledExportText lang])
                    else do
                        results <- exportOriginals b disk start end out
                        pure (either problem (reportVerification . snd) results)
            where
                disk = fromMaybe (defaultDisk b) directory
                state = openedState b
                providers = S.findAllStorage (bookStorage state)
                stores = map S.storageId providers
                resolveStorage text = case resolveId text stores of
                    Resolved key -> Just key
                    _ -> Nothing
                presentRedaction key = \case
                    RedactionPlanned copies ->
                        Outcome
                            ( Notice
                                Failed
                                ( [T.unwords [storageOf l, redactPlannedText lang] | l <- copies]
                                    <> [redactLimitsText lang, redactNeedsConfirmationText lang]
                                )
                            )
                            5
                    RedactionWaiting saved holds ->
                        done
                            ( [ redactDeclaredText lang (displayEvidenceIn (bookEvidence (openedState saved)) key)
                              , redactionText lang WaitingFileText
                              ]
                                <> holdLines lang (openedState saved) (toList holds)
                                <> [redactLimitsText lang]
                            )
                    RedactionDone saved results ->
                        Outcome
                            ( Notice
                                (if all (isRight . snd) results then Succeeded else Failed)
                                ( redactDeclaredText lang (displayEvidenceIn (bookEvidence (openedState saved)) key)
                                    : [ T.unwords
                                            [ storageOf l
                                            , either (redactRemainingText lang . storageErrorText lang) (const (redactDeletedText lang)) result
                                            ]
                                      | (l, result) <- results
                                      ]
                                        <> [redactLimitsText lang]
                                )
                            )
                            (if all (isRight . snd) results then 0 else 4)
                storageOf = displayIdAmong stores . S.locationStorage . S.locationInput
        refusal = \case
            CommitFailed err@(Refused _) -> Outcome (presentFailure lang plainLabels err) 1
            other -> problem other
        count :: [a] -> Text
        count rows = T.unwords [rowsLabelText lang, T.show (length rows)]
        presentScan state report = case scanOutcome report of
            WaitingForLease -> Outcome (Notice Failed [scanWaitingText lang]) 4
            kind ->
                done
                    ( [scanDespiteText lang | kind == ScannedDespiteLease]
                        <> [ scanDoneText
                                lang
                                (scanCandidates report)
                                (length (scanIdentified report))
                                (scanRecorded report)
                                (scanSkipped report)
                           ]
                        <> [scanTruncatedText lang | scanTruncated report]
                        <> [ T.unwords [displayEvidenceIn (bookEvidence state) e, locator]
                           | (e, locator) <- scanIdentified report
                           ]
                    )
        reportVerification results = case [ T.unwords [T.show i, verifyResultText lang result]
                                          | (i, result) <- zip [1 :: Int ..] results
                                          , result /= S.Passed
                                          ] of
            [] -> done [verifiedRowsText lang, count results]
            failures -> failed (checkResultText lang : count results : failures)
