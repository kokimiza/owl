-- | 印刷して読む証憑の一覧（index.txt）。電子データの保存に代わらない（設計書 6.20.8）。
module Query.Compliance.InspectionExport.Listing
    ( printable
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Domain.Book (BookState)
import Domain.Evidence (artifactOriginalName, evidenceId, evidenceKind, originalArtifact)
import Domain.Shared.DateRange (DateRange, rangeEnd, rangeStart)
import Query.Compliance.InspectionExport.Row
import Query.EvidenceSearch (EvidenceSearchView (..))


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
