-- | 原本と一覧の書き出し。
module Infrastructure.Originals.Export
    ( exportOriginals
    , inspectionReadme
    )
where

import Control.Monad (forM, unless)
import Control.Monad.Except (runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import Data.Foldable (for_)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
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
import Domain.Book (BookState, bookIdentity)
import Domain.Book.Settings (BookInput (..), Entity (..), EntityKind (..), bookContents)
import Domain.Shared.DateRange (mkDateRange)
import Domain.Shared.Digest (digestHex)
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
        outcome <-
            if isNothing (transactionDay row)
                then pure (Left (S.NotPerformed "UnconfirmedDate"))
                else liftIO do
                    result <- copyChecked b disk local (out </> "originals" </> name) e locations
                    pure (first asResult result)
        let
            path = either (const "") (const ("originals/" <> T.pack name)) outcome
            result = case outcome of
                Left problem -> problem
                Right ()
                    | isJust (amount row) && isJust (counterparty row) -> S.Passed
                    | otherwise -> S.NotPerformed "IncompleteFields"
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


{- | 表紙（README）：対象法人・期間・件数・欠落・検証結果・ファイル一覧と
ハッシュ・検索方法・原本の対応表・要確認の説明を日本語で示す。
-}
inspectionReadme
    :: BookState
    -> Day
    -> Day
    -> [InspectionRow]
    -> Int
    -> [(FilePath, BS.ByteString)]
    -> Text
inspectionReadme state start end rows reviewCount files =
    T.unlines $
        [ "税務調査向け出力（表紙）"
        , ""
        , "対象法人・事業者：" <> entityLabel
        , "帳簿名：" <> bookLabel
        , "対象期間：" <> T.show start <> " 〜 " <> T.show end
        , "証憑件数：" <> T.show (length rows) <> "件"
        , "検証済み（原本のハッシュが記録と一致）："
            <> T.show (length [() | InspectionRow _ _ _ S.Passed <- rows])
            <> "件"
        , "欠落・検証失敗・未実施："
            <> T.show (length [() | InspectionRow _ _ _ result <- rows, result /= S.Passed])
            <> "件（内訳は index.csv の「検証結果」と下の「要確認・欠落」を参照）"
        , "要確認（帳簿全体）：" <> T.show reviewCount <> "件（complete.json の needs_review に一覧）"
        , ""
        , "■ ファイル一覧（ハッシュは SHA-256。README.txt 自身は除く）"
        ]
            <> [ "  " <> T.pack fileName <> "  " <> digestHex (E.hashContent bytes)
               | (fileName, bytes) <- files
               ]
            <> [ "  originals/（証憑の原本。ファイル名とハッシュは index.csv の対応表を参照）"
               , "  README.txt（この表紙）"
               , ""
               , "■ 帳簿の表（人間向け、Excelで開けるCSV）"
               , "  01_仕訳帳.csv：対象期間の仕訳明細（借方金額・貸方金額・消費税区分・証憑ファイル名）"
               , "  02_総勘定元帳.csv：勘定科目ごとの明細と残高（通常残高側を正）"
               , "  03_試算表.csv：対象期間終了日時点の借方・貸方合計と残高"
               , "  04_貸借対照表.csv：対象期間終了日時点の資産・負債・純資産"
               , "  05_損益計算書.csv：対象期間内の収益・費用"
               , "  complete.json：会計記録・税務判定・法定保存の評価・訂正履歴・監査の証跡（機械可読）"
               , ""
               , "■ 検索方法"
               , "  証憑を探すときは index.csv を開き、「取引年月日」「金額（円）」「取引先名」で絞り込んでください。"
               , "  「証憑ファイル名（出力先）」が originals/ の中の原本、「元のファイル名」が受領時の名前です。"
               , "  「関連仕訳ID」で 01_仕訳帳.csv の「仕訳ID」を検索すると、対応する仕訳と勘定科目が分かります。"
               , "  仕訳から証憑を探すときは 01_仕訳帳.csv の「証憑ファイル名」列を参照してください。"
               , ""
               , "■ 原本の対応表（出力先ファイル名 ← 元のファイル名、証憑ID）"
               ]
            <> [ "  "
                    <> (if T.null path then "（欠落のため出力なし）" else path)
                    <> " ← "
                    <> E.artifactOriginalName (E.originalArtifact (original view))
                    <> "（証憑ID "
                    <> T.pack (show (E.evidenceId (original view)))
                    <> "）"
               | InspectionRow view _ path _ <- rows
               ]
            <> [ ""
               , "■ 要確認・欠落の説明"
               ]
            <> ( if null reviewLines
                    then ["  ありません。"]
                    else reviewLines
               )
            <> [ ""
               , "注記：この一式は写しであり正本ではありません。平文で暗号化されていません。"
               , "注記：専門家の保証でも税務当局の認定でもありません。"
               ]
    where
        (entityLabel, bookLabel) = case bookIdentity state of
            Nothing -> ("（帳簿が未作成）", "（帳簿が未作成）")
            Just book ->
                let
                    contents = bookContents book
                    Entity entityName entityKind = accountingEntity contents
                    kindLabel = case entityKind of
                        Corporation -> "法人"
                        SoleProprietor -> "個人事業主"
                        Individual -> "個人"
                in
                    (entityName <> "（" <> kindLabel <> "）", bookName contents)
        reviewLines =
            [ "  - "
                <> maybe "取引年月日未確認" T.show (transactionDay view)
                <> " "
                <> maybe "取引先未確認" id (counterparty view)
                <> "："
                <> T.intercalate "、" reasons
            | row@(InspectionRow view _ _ _) <- rows
            , let
                reasons = reviewReasonsOf state row
            , not (null reasons)
            ]
