{- | 税務調査向け一式の証憑一覧（設計書 6.20.8）。

日付が未確認なら期間外と断定せず、照合不能な行として一覧に残す。
列名・分類・検証結果・要確認は日本語で示し、原本ファイル名は
拡張子付きの人間向けの名前に対応付ける。
-}
module Query.Compliance.InspectionExport
    ( InspectionRow (..)
    , inspectionRows
    , columns
    , values
    , printable
    , humanFileName
    , verificationLabel
    , reviewReasonsOf
    , withheld
    , copiedResult
    , inspectionReadme
    )
where

import Data.ByteString (ByteString)
import Data.Char (isAlphaNum)
import Data.List (sortOn)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Book (BookState, bookChart, bookEvidence, bookIdentity, bookLedger, bookPreservation)
import Domain.Book.Account (code, findAccount, name)
import Domain.Book.Settings (BookInput (..), Entity (..), EntityKind (..), bookContents)
import Domain.Evidence
    ( DocumentFields (..)
    , DocumentKind (..)
    , FieldReading (..)
    , LinkStatus (Linked)
    , TaxRateAmount (..)
    , artifactId
    , artifactMediaType
    , artifactOriginalName
    , contentHash
    , evidenceId
    , evidenceKind
    , findAllLinks
    , isUnconfirmed
    , linkStatus
    , linkSubject
    , linkedEvidence
    , originalArtifact
    , readField
    )
import Domain.Ledger.Journal
    ( EntryId
    , entryId
    , findDraftEntries
    , findPostedEntries
    , journalLines
    , lineAccount
    )
import Domain.Preservation
    ( PreservationProfile (..)
    , classifiedProfile
    , classify
    , findClassification
    )
import Domain.Shared.DateRange (DateRange, containsDay, rangeEnd, rangeStart)
import Domain.Shared.Digest (digestAlgorithm, digestHex)
import Domain.Shared.Id (Id (..), LineId (..))
import Domain.Shared.Money (minor)
import Domain.Shared.Ref (EntityRef (..))
import Query.EvidenceSearch (EvidenceSearchView (..), projectAll)

import Domain.Evidence qualified as E
import Domain.Storage qualified as S


inspectionRows :: DateRange -> BookState -> [EvidenceSearchView]
inspectionRows period state =
    sortOn
        (\row -> (transactionDay row, counterparty row, evidenceId (original row)))
        (filter (all (containsDay period) . transactionDay) (projectAll state))


columns :: [Text]
columns =
    [ "取引年月日"
    , "金額（円）"
    , "取引先名"
    , "分類"
    , "検証結果"
    , "文書種別"
    , "発行者"
    , "受領者"
    , "消費税額（円）"
    , "関連仕訳ID"
    , "勘定科目"
    , "証憑ファイル名（出力先）"
    , "元のファイル名"
    , "証憑ID"
    , "原本ID"
    , "ハッシュ（アルゴリズム）"
    , "ハッシュ値"
    , "保存先ID"
    , "対象期間開始日"
    , "対象期間終了日"
    , "要確認"
    , "要確認理由"
    ]


data InspectionRow = InspectionRow EvidenceSearchView [S.StorageId] Text S.VerificationResult


values :: BookState -> DateRange -> InspectionRow -> [Text]
values state period row@(InspectionRow view sources file result) =
    [ maybe "" T.show (transactionDay view)
    , maybe "" T.show (amount view)
    , fromMaybe "" (counterparty view)
    , classificationLabel state e
    , verificationLabel result
    , documentKindLabel (evidenceKind e)
    , readingText dfIssuer
    , readingText dfRecipient
    , maybe "" T.show taxAmount
    , T.intercalate ";" (map uuidText relatedEntries)
    , T.intercalate "、" relatedAccounts
    , file
    , artifactOriginalName artifact
    , uuidText (evidenceId e)
    , uuidText (artifactId artifact)
    , digestAlgorithm hash
    , digestHex hash
    , T.intercalate "|" (map uuidText sources)
    , T.show (rangeStart period)
    , T.show (rangeEnd period)
    , if null reasons then "なし" else "要確認"
    , T.intercalate "、" reasons
    ]
    where
        e = original view
        artifact = originalArtifact e
        hash = contentHash e
        reasons = reviewReasonsOf state row
        readingText field = case readField field e of
            ConfirmedValue value -> value
            UnconfirmedValue value -> value
            NotRecorded -> ""
        taxAmount = case readField dfTaxBreakdown e of
            ConfirmedValue breakdown -> Just (sum (map (minor . traTaxAmount) breakdown))
            UnconfirmedValue breakdown -> Just (sum (map (minor . traTaxAmount) breakdown))
            NotRecorded -> Nothing
        (relatedEntries, relatedAccounts) = relatedOf state e


uuidText :: Id k -> Text
uuidText (Id i) = UUID.toText i


classificationLabel :: BookState -> E.Evidence -> Text
classificationLabel state e =
    case profile of
        ElectronicTransactionPreservation -> "電子取引データの保存"
        ScannerPreservation -> "スキャナ保存"
        ElectronicBookPreservation -> "電子帳簿の保存"
        TaxDocumentPreservation -> "税務関係書類の保存"
        PendingClassification -> "分類未確定"
        NonStatutoryReference -> "法定保存の対象外（参考資料）"
    where
        profile =
            maybe
                (classify (E.acquisitionMethod (E.artifactAcquisition (originalArtifact e))))
                classifiedProfile
                (findClassification (evidenceId e) (bookPreservation state))


documentKindLabel :: DocumentKind -> Text
documentKindLabel = \case
    Invoice -> "請求書"
    Receipt -> "領収書"
    CreditNote -> "貸方通知書（返品・値引き等）"
    DebitNote -> "借方通知書"
    DeliveryNote -> "納品書"
    Contract -> "契約書"
    PurchaseOrder -> "発注書"
    BankStatement -> "銀行明細"
    CardStatement -> "カード明細"
    PaymentNotice -> "支払通知書"
    OtherBusinessDocument other -> "その他の書類：" <> other


verificationLabel :: S.VerificationResult -> Text
verificationLabel = \case
    S.Passed -> "検証済み（原本のハッシュが記録と一致）"
    S.Failed S.HashMismatch -> "検証失敗：原本の内容が記録と一致しない（改変または破損の疑い）"
    S.Failed S.ObjectNotFound -> "欠落：原本が見つからない"
    S.Failed S.AccessDenied -> "検証失敗：原本を読めない（権限）"
    S.Failed S.StorageUnreachable -> "検証失敗：保存先に接続できない"
    S.Failed S.ReadError -> "検証失敗：原本の読み取りエラー"
    S.Failed (S.OtherFailure detail) -> "検証失敗：" <> detail
    S.NotPerformed reason
        | reason == undatedReason -> "未実施：取引年月日が未確認のため対象期間に含めていない"
        | reason == incompleteReason -> "要確認：金額または取引先名が未確認"
        | otherwise -> "未実施：" <> reason


{- | 原本を写さない理由。取引年月日が未確認の証憑は、対象期間のものと断定せず、一覧にだけ残す。
期間に入るか分からない原本を、期間のものとして渡さないため。
-}
withheld :: EvidenceSearchView -> Maybe S.VerificationResult
withheld view
    | isNothing (transactionDay view) = Just (S.NotPerformed undatedReason)
    | otherwise = Nothing


-- | 原本を写せたときの検証結果。金額か取引先名が未確認なら、検証済みとはしない。
copiedResult :: EvidenceSearchView -> S.VerificationResult
copiedResult view
    | isJust (amount view) && isJust (counterparty view) = S.Passed
    | otherwise = S.NotPerformed incompleteReason


undatedReason, incompleteReason :: Text
undatedReason = "UnconfirmedDate"
incompleteReason = "IncompleteFields"


-- | 要確認・欠落の日本語の理由（隠さない）。
reviewReasonsOf :: BookState -> InspectionRow -> [Text]
reviewReasonsOf _state (InspectionRow view _sources _file result) =
    ["取引年月日が未確認" | Nothing <- [transactionDay view]]
        <> ["金額が未確認" | Nothing <- [amount view]]
        <> ["取引先名が未確認" | Nothing <- [counterparty view]]
        <> [ verificationLabel result
           | result /= S.Passed
           ]
        <> [ "発行者が未確認"
           | isUnconfirmed (readField dfIssuer e)
           ]
        <> [ "受領者が未確認"
           | isUnconfirmed (readField dfRecipient e)
           ]
        <> [ "消費税額の内訳が未記録"
           | evidenceKind e == Invoice
           , NotRecorded <- [readField dfTaxBreakdown e]
           ]
    where
        e = original view


-- | 証憑に関連付けられた仕訳と、その勘定科目（コード＋名前）。
relatedOf :: BookState -> E.Evidence -> ([EntryId], [Text])
relatedOf state e = (entries, accounts)
    where
        subjects =
            [ linkSubject link
            | link <- findAllLinks (bookEvidence state)
            , linkStatus link == Linked
            , linkedEvidence link == evidenceId e
            ]
        entries =
            [ entry
            | subject <- subjects
            , entry <- case subject of
                RefJournal entry -> [entry]
                RefLine (LineId entry _) -> [entry]
                _ -> []
            ]
        allEntries =
            findPostedEntries (bookLedger state) <> findDraftEntries (bookLedger state)
        accounts =
            [ code account <> " " <> name account
            | entry <- allEntries
            , entryId entry `elem` entries
            , line <- journalLines entry
            , Just account <- [findAccount (lineAccount line) (bookChart state)]
            ]


{- | 原本の出力ファイル名：連番・取引年月日・取引先・元の名前・拡張子。
拡張子が元の名前になければメディア種別から付ける。
-}
humanFileName :: Int -> EvidenceSearchView -> Text
humanFileName index view =
    T.intercalate
        "_"
        (filter (not . T.null) [serial, datePart, partyPart, basePart])
        <> extension
    where
        e = original view
        artifact = originalArtifact e
        originalName = artifactOriginalName artifact
        serial = T.justifyRight 3 '0' (T.show index)
        datePart = maybe "日付未確認" T.show (transactionDay view)
        partyPart = sanitize (fromMaybe "" (counterparty view))
        (base, ext) = splitExtension originalName
        basePart = sanitize base
        extension
            | not (T.null ext) = "." <> sanitize ext
            | otherwise = mediaExtension (artifactMediaType artifact)
        splitExtension value = case T.breakOnEnd "." value of
            (before, after)
                | not (T.null before)
                , T.length after <= 10
                , T.all isAlphaNum after ->
                    (T.dropEnd 1 before, after)
            _ -> (value, "")
        sanitize =
            T.map (\c -> if c `elem` ("\\/:*?\"<>| \t\n\r" :: String) then '_' else c)
                . T.strip
        mediaExtension = \case
            "application/pdf" -> ".pdf"
            "image/png" -> ".png"
            "image/jpeg" -> ".jpg"
            "image/gif" -> ".gif"
            "text/csv" -> ".csv"
            "text/plain" -> ".txt"
            "application/json" -> ".json"
            "application/xml" -> ".xml"
            "text/xml" -> ".xml"
            _ -> ".bin"


printable :: BookState -> DateRange -> [InspectionRow] -> Text
printable state period rows =
    T.unlines
        ( [ "電子取引データ一覧  " <> T.show (rangeStart period) <> " ～ " <> T.show (rangeEnd period)
          , "この書面は電子データの保存に代わるものではありません。"
          , "件数："
                <> T.show (length rows)
                <> "件、要確認・欠落："
                <> T.show (length [() | row <- rows, not (null (reviewReasonsOf state row))])
                <> "件"
          ]
            <> concatMap render rows
        )
    where
        render row@(InspectionRow view _ path result) =
            let
                e = original view
                filename = artifactOriginalName (originalArtifact e)
                reasons = reviewReasonsOf state row
            in
                [ ""
                , T.unwords
                    [ maybe "未確認" T.show (transactionDay view)
                    , maybe "未確認" clean (counterparty view)
                    , maybe "未確認" T.show (amount view)
                    , "円"
                    , documentKindLabel (evidenceKind e)
                    ]
                , "  証憑ID " <> uuidText (evidenceId e) <> "  元のファイル名 " <> clean filename
                , "  出力先 " <> (if T.null path then "なし（欠落）" else path)
                , "  検証結果 " <> verificationLabel result
                ]
                    <> ["  要確認：" <> T.intercalate "、" reasons | not (null reasons)]
        clean = T.unwords . T.words


{- | 表紙（README）：対象法人・期間・件数・欠落・検証結果・ファイル一覧と
ハッシュ・検索方法・原本の対応表・要確認の説明を日本語で示す。
-}
inspectionReadme
    :: BookState
    -> Day
    -> Day
    -> [InspectionRow]
    -> Int
    -> [(FilePath, ByteString)]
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
                    <> artifactOriginalName (originalArtifact (original view))
                    <> "（証憑ID "
                    <> uuidText (evidenceId (original view))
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
                <> fromMaybe "取引先未確認" (counterparty view)
                <> "："
                <> T.intercalate "、" reasons
            | row@(InspectionRow view _ _ _) <- rows
            , let
                reasons = reviewReasonsOf state row
            , not (null reasons)
            ]
