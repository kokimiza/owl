-- | 6.20.8。日付が未確認なら期間外と断定せず、照合不能な行として一覧に残す。
module Query.Compliance.InspectionExport (InspectionRow (..), inspectionRows, columns, values, printable) where

import Data.List (sortOn)
import Data.Text (Text)

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Book (BookState)
import Domain.Shared.DateRange (DateRange, containsDay, rangeEnd, rangeStart)
import Domain.Shared.Digest (digestAlgorithm, digestHex)
import Domain.Shared.Id (Id (..))
import Query.EvidenceSearch

import Domain.Evidence qualified as E
import Domain.Storage qualified as S


inspectionRows :: DateRange -> BookState -> [EvidenceSearchView]
inspectionRows period state =
    sortOn
        (\row -> (transactionDay row, counterparty row, E.evidenceId (original row)))
        (filter (all (containsDay period) . transactionDay) (projectAll state))


columns :: [Text]
columns =
    [ "date"
    , "amount_jpy"
    , "counterparty"
    , "evidence_id"
    , "artifact_id"
    , "original_name"
    , "algorithm"
    , "hash"
    , "storage"
    , "classification"
    , "from"
    , "to"
    , "file"
    , "verification"
    ]


data InspectionRow = InspectionRow EvidenceSearchView [S.StorageId] Text S.VerificationResult


values :: DateRange -> InspectionRow -> [Text]
values period (InspectionRow row sources file result) =
    [ maybe "" T.show (transactionDay row)
    , maybe "" T.show (amount row)
    , maybe "" id (counterparty row)
    , uuid (E.evidenceId e)
    , uuid (E.artifactId artifact)
    , E.artifactOriginalName artifact
    , digestAlgorithm hash
    , digestHex hash
    , T.intercalate "|" (map uuid sources)
    , "ElectronicTransactionPreservation"
    , T.show (rangeStart period)
    , T.show (rangeEnd period)
    , file
    , T.show result
    ]
    where
        uuid :: Id k -> Text
        uuid (Id i) = UUID.toText i
        e = original row
        artifact = E.originalArtifact e
        hash = E.contentHash e


printable :: DateRange -> [InspectionRow] -> Text
printable period rows =
    T.unlines
        ( [ "電子取引データ一覧  " <> T.show (rangeStart period) <> " ～ " <> T.show (rangeEnd period)
          , "この書面は電子データの保存に代わるものではありません。"
          ]
            <> concatMap render rows
        )
    where
        render (InspectionRow row _ path result) =
            let
                e = original row
                Id key = E.evidenceId e
                filename = E.artifactOriginalName (E.originalArtifact e)
            in
                [ ""
                , T.unwords
                    [ maybe "未確認" T.show (transactionDay row)
                    , maybe "未確認" clean (counterparty row)
                    , maybe "未確認" T.show (amount row)
                    , "JPY"
                    ]
                , "  " <> UUID.toText key <> "  " <> clean filename
                , "  " <> path <> "  " <> T.show result
                ]
        clean = T.unwords . T.words
