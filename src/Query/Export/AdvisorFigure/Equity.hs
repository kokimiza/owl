-- | 純資産の行：利益の派生の行と、期首から期末までの変動（設計書 6.19.6、FR-RUL-007）。
module Query.Export.AdvisorFigure.Equity
    ( derivedFigure
    , equityChangeFigure
    , equityChangeDetails
    )
where

import Data.Text (Text)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Book (BookState, bookChart)
import Domain.Book.Account
    ( Account
    , AccountType (Equity)
    , Side (..)
    , accountId
    , accountType
    , code
    , findAccount
    , name
    )
import Domain.Ledger.Journal
    ( JournalEntry
    , accountingDate
    , amountOn
    , description
    , entryId
    , journalLines
    , lineAccount
    )
import Query.Export.Document
import Query.Export.Value


-- | 収益と費用から導いた利益の行。利益は純資産の科目に記録されない。
derivedFigure :: Text -> Text -> Integer -> Integer -> ExportValue
derivedFigure key label opening amount =
    ValueObject
        [ ("figure_key", text key)
        , ("label", text label)
        , ("account_code", ValueNull)
        , ("account_type", text "equity")
        , ("account_type_label", text "純資産")
        , ("normal_side_label", text "貸方")
        , ("normal_balance_yen", text (T.show amount))
        , ("opening_yen", text (T.show opening))
        , ("debit_minor", text "")
        , ("credit_minor", text "")
        , ("net_minor", text "")
        , ("taxable_base_yen", text "")
        , ("tax_amount_yen", text "")
        , ("deduction_yen", text "")
        , ("currency", text "JPY")
        , ("mapping_status", text "undecided")
        , ("form_field", text "")
        , ("mapping_status_label", text "未確定（推測で欄に当てはめていない）")
        , ("needs_review_label", text "なし")
        , ("needs_review_reason", text "")
        , ("basis", text "収益と費用の確定仕訳から導出")
        , ("derivation", text "利益は純資産の科目に記録されないため、貸借を合わせる派生の行として示す")
        ]


-- | 純資産の科目の、期首から期末までの変動。
equityChangeFigure :: Text -> Text -> Integer -> Integer -> ExportValue
equityChangeFigure key label opening closing =
    ValueObject
        [ ("figure_key", text ("equity-change:" <> key))
        , ("label", text ("純資産の変動：" <> label))
        , ("account_code", ValueNull)
        , ("account_type", text "equity")
        , ("account_type_label", text "純資産")
        , ("normal_side_label", text "貸方")
        , ("normal_balance_yen", text (T.show closing))
        , ("opening_yen", text (T.show opening))
        , ("increase_yen", text (T.show (max 0 (closing - opening))))
        , ("decrease_yen", text (T.show (max 0 (opening - closing))))
        , ("debit_minor", text "")
        , ("credit_minor", text "")
        , ("net_minor", text "")
        , ("taxable_base_yen", text "")
        , ("tax_amount_yen", text "")
        , ("deduction_yen", text "")
        , ("currency", text "JPY")
        , ("mapping_status", text "undecided")
        , ("form_field", text "")
        , ("mapping_status_label", text "未確定（推測で欄に当てはめていない）")
        , ("needs_review_label", text "なし")
        , ("needs_review_reason", text "")
        , ("basis", text "期首残高と対象期間内の確定仕訳から導出")
        , ("derivation", text "増加・減少は期末残高と期首残高の差。内訳は仕訳ごとの行で示す")
        ]


-- | 対象期間内の純資産の科目の変動を、仕訳ごとに示す。
equityChangeDetails :: BookState -> [JournalEntry] -> [ExportValue]
equityChangeDetails state entries =
    [ ValueObject
        [ ("figure_key", text ("equity-change-detail:" <> code account <> ":" <> idText (entryId entry)))
        ,
            ( "label"
            , text
                ( "純資産の変動の内訳："
                    <> name account
                    <> " "
                    <> dayText (accountingDate entry)
                    <> " "
                    <> description entry
                )
            )
        , ("account_code", text (code account))
        , ("account_type", text "equity")
        , ("account_type_label", text "純資産")
        , ("normal_side_label", text "貸方")
        , ("normal_balance_yen", text (T.show change))
        , ("opening_yen", text "")
        , ("increase_yen", text (T.show (max 0 change)))
        , ("decrease_yen", text (T.show (max 0 (negate change))))
        , ("debit_minor", text "")
        , ("credit_minor", text "")
        , ("net_minor", text "")
        , ("taxable_base_yen", text "")
        , ("tax_amount_yen", text "")
        , ("deduction_yen", text "")
        , ("currency", text "JPY")
        , ("mapping_status", text "undecided")
        , ("form_field", text "")
        , ("mapping_status_label", text "未確定（推測で欄に当てはめていない）")
        , ("needs_review_label", text "なし")
        , ("needs_review_reason", text "")
        , ("basis", text ("構成仕訳 " <> idText (entryId entry)))
        , ("derivation", text "対象期間内の純資産科目の明細を仕訳ごとに集計")
        ]
    | entry <- entries
    , (account, change) <- equityChangesOf state entry
    , change /= 0
    ]


equityChangesOf :: BookState -> JournalEntry -> [(Account, Integer)]
equityChangesOf state entry =
    Map.elems $
        Map.fromListWith
            (\(a, x) (_, y) -> (a, x + y))
            [ (accountId account, (account, amountOn Credit line))
            | line <- journalLines entry
            , Just account <- [findAccount (lineAccount line) (bookChart state)]
            , accountType account == Equity
            ]
