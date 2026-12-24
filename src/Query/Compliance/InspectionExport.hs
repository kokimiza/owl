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
    )
where

import Data.Char (isAlphaNum)
import Data.List (sortOn)
import Data.Maybe (fromMaybe)
import Data.Text (Text)

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Book (BookState, bookChart, bookEvidence, bookLedger, bookPreservation)
import Domain.Book.Account (code, findAccount, name)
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
    S.NotPerformed "UnconfirmedDate" -> "未実施：取引年月日が未確認のため対象期間に含めていない"
    S.NotPerformed "IncompleteFields" -> "要確認：金額または取引先名が未確認"
    S.NotPerformed detail -> "未実施：" <> detail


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
        isUnconfirmed = \case
            UnconfirmedValue _ -> True
            _ -> False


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
