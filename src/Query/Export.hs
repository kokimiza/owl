{- | 読み取りモデル：外部形式への出力（設計書 10.4、FR-EXP-001〜006・FR-INT-003）。

仕訳・確定報告・追跡情報・帳簿全体の現在状態を、符号化前の構造化された値として返す。
CSV・JSON・テキストへの符号化とファイルへの書込は基盤層（'Infrastructure.ExportFile'）が担い、
利用者への文言（平文であること、正本でないこと、欠落の明示）は
プレゼンテーション層がカタログから引く。金額は最小通貨単位の 10 進文字列で表し、
浮動小数点数にも、精度を失う JSON 数値にもしない（DEC-004）。

識別子は短縮形式でなく正式な UUID で出す（外部で突き合わせられるように）。
証憑の原本と所在はどの出力にも含めず、欠落として明示する。
-}
module Query.Export
    ( ExportFormat (..)
    , ExportScope (..)
    , emptyExportScope
    , ExportOmission (..)
    , omissionCode
    , ExportValue (..)
    , ExportTable (..)
    , ExportDocument (..)
    , ExportError (..)
    , journalExport
    , reportExport
    , traceExport
    , allExport
    , AggregateExport (..)
    , recordValue
    , aggregateClassification
    , inspectionExport
    , hledgerExport
    , beancountExport
    , AdvisorDocument (..)
    , advisorDocumentCode
    , parseAdvisorDocument
    , advisorExport
    , statementTables
    , needsReviewItems
    )
where

import Query.Export.Advisor
import Query.Export.AdvisorDocument
import Query.Export.Aggregate
import Query.Export.All
import Query.Export.Beancount
import Query.Export.Document
import Query.Export.Hledger
import Query.Export.Inspection
import Query.Export.Journal
import Query.Export.Report
import Query.Export.Review
import Query.Export.Statement
import Query.Export.Trace

