-- | 証憑の一覧表（index.csv）の列と値（設計書 6.20.8）。
module Query.Compliance.InspectionExport.Table
    ( columns
    , values
    , classificationLabel
    , relatedOf
    )
where

import Data.Maybe (fromMaybe)
import Data.Text (Text)

import Data.Text qualified as T

import Domain.Book (BookState, bookChart, bookEvidence, bookLedger, bookPreservation)
import Domain.Book.Account (code, findAccount, name)
import Domain.Evidence
    ( DocumentFields (..)
    , FieldReading (..)
    , LinkStatus (Linked)
    , TaxRateAmount (..)
    , artifactId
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
import Domain.Shared.DateRange (DateRange, rangeEnd, rangeStart)
import Domain.Shared.Digest (digestAlgorithm, digestHex)
import Domain.Shared.Id (LineId (..))
import Domain.Shared.Money (minor)
import Domain.Shared.Ref (EntityRef (..))
import Query.Compliance.InspectionExport.Row
import Query.EvidenceSearch (EvidenceSearchView (..))

import Domain.Evidence qualified as E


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
