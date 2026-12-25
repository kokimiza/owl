-- | 報告書の書き出しの列（設計書 10.4、FR-EXP-003）。
module Query.Export.Report.Column
    ( reportColumns
    )
where

import Data.Text (Text)


-- 財務情報（FR-EXP-003） -----------------------------------------------------

reportColumns :: [(Text, Text)]
reportColumns =
    [ ("report_title", "報告書名")
    , ("report_kind_label", "報告書区分")
    , ("report_status_label", "報告書状態")
    , ("range_from", "対象期間開始日")
    , ("range_to", "対象期間終了日")
    , ("label", "表示項目")
    , ("account_code", "勘定科目コード")
    , ("normal_side_label", "通常残高側")
    , ("amount_minor", "金額（円）")
    , ("debit_minor", "借方合計（円）")
    , ("credit_minor", "貸方合計（円）")
    , ("currency", "通貨")
    , ("depth", "階層")
    , ("needs_review_label", "要確認")
    , ("needs_review_reason", "要確認理由")
    , ("basis", "根拠")
    , ("derivation", "導出方法")
    , ("report_id", "報告書ID")
    , ("figure_key", "表示項目キー")
    , ("parent_key", "親項目キー")
    , ("account_id", "勘定科目ID")
    , ("effect_decision_ids", "影響した判断ID")
    ]
