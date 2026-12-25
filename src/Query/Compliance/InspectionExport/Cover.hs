-- | 一式の表紙（README.txt）：対象・件数・ファイルのハッシュ・検索方法・要確認（設計書 6.20.8）。
module Query.Compliance.InspectionExport.Cover
    ( inspectionReadme
    )
where

import Data.ByteString (ByteString)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Text qualified as T

import Domain.Book (BookState, bookIdentity)
import Domain.Book.Settings (BookInput (..), Entity (..), EntityKind (..), bookContents)
import Domain.Evidence (artifactOriginalName, evidenceId, originalArtifact)
import Domain.Shared.Digest (digestHex)
import Query.Compliance.InspectionExport.Row
import Query.EvidenceSearch (EvidenceSearchView (..))

import Domain.Evidence qualified as E
import Domain.Storage qualified as S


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
