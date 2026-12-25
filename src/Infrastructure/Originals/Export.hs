-- | 原本と一覧の書き出し。
module Infrastructure.Originals.Export
    ( exportOriginals
    )
where

import Control.Monad (forM, unless)
import Control.Monad.Except (runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import Data.Foldable (for_)
import Data.Time.Calendar (Day)
import System.Directory (createDirectory)
import System.FilePath ((</>))

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Csv qualified as Csv
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Application.Command.Compliance.RecordInspectionExport
import Application.Port.Compliance.RecordInspectionExport
import Domain.Shared.DateRange (mkDateRange)
import Infrastructure.ExportFile (renderExport)
import Infrastructure.OpenBook.Session
import Infrastructure.Originals.Operation
import Infrastructure.Originals.Read
import Infrastructure.Storage.Local
import Query.Compliance.InspectionExport
import Query.EvidenceSearch
import Query.Export
    ( ExportDocument (..)
    , ExportFormat (ExportCsv, ExportJson)
    , ExportScope (..)
    , ExportTable (tableRows)
    , emptyExportScope
    , inspectionExport
    , needsReviewItems
    , statementTables
    )
import Query.Traceability (projectTrace)

import Domain.Evidence qualified as E
import Domain.Storage qualified as S


exportOriginals
    :: OpenBook
    -> FilePath
    -> Day
    -> Day
    -> FilePath
    -> IO (Either OriginalError (OpenBook, [S.VerificationResult]))
exportOriginals b disk start end out = runExceptT do
    period <- maybe (throwError InvalidPeriod) pure (mkDateRange start end)
    let
        state = openedState b
        rows = inspectionRows period state
        scope = emptyExportScope {scopeFrom = Just start, scopeTo = Just end}
    -- 完全版（FR-INS-005）の区画を先に作る。履歴を再生できなければ、
    -- 原本だけの一式を完全なものとして渡さない。
    complete <- case projectTrace (openedTxHistory b) of
        Left _ -> throwError OutputMismatch
        Right projection ->
            case inspectionExport
                ExportJson
                scope
                state
                projection of
                Left _ -> throwError OutputMismatch
                Right document -> pure (renderExport [] document)
    tables <- case statementTables scope state of
        Left _ -> throwError OutputMismatch
        Right tables' -> pure tables'
    storage (storageIO (createDirectory out >> createDirectory (out </> "originals")))
    local <- liftIO (localInput disk)
    entries <- forM (zip [1 ..] rows) \(index, row) -> do
        let
            e = original row
            locations = locationsOf b e
            sources = map (S.locationStorage . S.locationInput) locations
            name = T.unpack (humanFileName index row)
        outcome <- case withheld row of
            Just reason -> pure (Left reason)
            Nothing ->
                liftIO (first asResult <$> copyChecked b disk local (out </> "originals" </> name) e locations)
        let
            path = either (const "") (const ("originals/" <> T.pack name)) outcome
            result = either id (const (copiedResult row)) outcome
        pure ((E.evidenceId e, result), InspectionRow row sources path result)
    let
        table = map snd entries
        results = map fst entries
        csv =
            BS.pack [0xEF, 0xBB, 0xBF]
                <> LBS.toStrict (Csv.encode (columns : map (values state period) table))
        indexText = TE.encodeUtf8 (printable state period table)
        statementFiles =
            [ ( T.unpack fileName
              , renderExport
                    []
                    ExportDocument {
                        documentKind = "statement"
                        , documentFormat = ExportCsv
                        , documentTable = Just table'
                        , documentJson = Nothing
                        , documentText = Nothing
                        , documentRows = Just (length (tableRows table'))
                        , documentOmissions = []
                        }
              )
            | (fileName, table') <- tables
            ]
        writtenFiles =
            [("index.csv", csv), ("index.txt", indexText), ("complete.json", complete)]
                <> statementFiles
        readme =
            TE.encodeUtf8
                ( inspectionReadme
                    state
                    start
                    end
                    table
                    (length (needsReviewItems scope state))
                    writtenFiles
                )
    for_ writtenFiles \(fileName, bytes) -> saveChecked (out </> fileName) bytes
    saveChecked (out </> "README.txt") readme
    case NE.nonEmpty results of
        Nothing -> pure (b, [])
        Just items -> do
            (saved, ()) <-
                commit (runUseCase b \env st -> recordInspectionExport env st (InspectionRequest period items))
            pure (saved, map snd results)
    where
        saveChecked path bytes = do
            actual <- storage (storageIO (BS.writeFile path bytes >> BS.readFile path))
            unless (actual == bytes) (throwError OutputMismatch)
