-- | 仕訳の書き出しの列（設計書 10.4、FR-EXP-002）。
module Query.Export.Journal.Column
    ( journalColumns
    )
where

import Data.Text (Text)


-- 仕訳（FR-EXP-002） ---------------------------------------------------------

journalColumns :: [(Text, Text)]
journalColumns =
    [ ("accounting_date", "会計日")
    , ("journal_id", "仕訳ID")
    , ("line_no", "明細番号")
    , ("entry_status_label", "仕訳状態")
    , ("entry_kind_label", "仕訳区分")
    , ("account_code", "勘定科目コード")
    , ("account_name", "勘定科目名")
    , ("subaccount_code", "補助科目コード")
    , ("subaccount_name", "補助科目名")
    , ("side_label", "貸借区分")
    , ("debit_amount_yen", "借方金額（円）")
    , ("credit_amount_yen", "貸方金額（円）")
    , ("amount_minor", "金額（円）")
    , ("currency", "通貨")
    , ("tax_treatment_label", "消費税区分")
    , ("tax_rate", "消費税率")
    , ("tax_rate_basis", "消費税率の根拠")
    , ("tax_inclusive_label", "税込・税抜")
    , ("tax_unconfirmed_label", "消費税の未確認の項目")
    , ("party_registration_number", "相手方の登録番号")
    , ("party_registration_label", "登録番号の確認")
    , ("party_registration_checked_on", "登録番号の確認日")
    , ("tax_amount_yen", "消費税額（円）")
    , ("description", "摘要")
    , ("counterparty_name", "取引先名")
    , ("department_name", "部門名")
    , ("office_name", "拠点名")
    , ("dimension_labels", "分析軸")
    , ("due_date", "支払・回収期日")
    , ("memo", "メモ")
    , ("evidence_file_names", "証憑ファイル名")
    , ("evidence_ids", "証憑ID")
    , ("decision_ids", "判断ID")
    , ("fact_ids", "事実ID")
    , ("needs_review_label", "要確認")
    , ("needs_review_reason", "要確認理由")
    , ("basis", "根拠")
    , ("derivation", "導出方法")
    , ("account_id", "勘定科目ID")
    , ("subaccount_id", "補助科目ID")
    , ("counterparty_id", "取引先ID")
    , ("department_id", "部門ID")
    , ("office_id", "拠点ID")
    , ("resource_id", "資産ID")
    , ("origin_kind", "由来区分")
    , ("related_entry_id", "関連仕訳ID")
    , ("reversed_by_id", "取消仕訳ID")
    ]
