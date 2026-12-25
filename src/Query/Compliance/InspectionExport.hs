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

import Query.Compliance.InspectionExport.Cover
import Query.Compliance.InspectionExport.FileName
import Query.Compliance.InspectionExport.Listing
import Query.Compliance.InspectionExport.Row
import Query.Compliance.InspectionExport.Table

