-- | 勘定科目の行（設計書 6.19.6、FR-RUL-007）。
module Query.Export.AdvisorFigure.Account
    ( figureValue
    )
where

import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Book.Account (Account, accountType, code, deriveNormalBalance, deriveNormalSide, name)
import Domain.Ledger.Journal (EntryId)
import Query.Export.Document
import Query.Export.JournalWord
import Query.Export.Value
import Query.FilingForm (FormField, fieldBasis, fieldLabel)


-- | 科目の金額と、申告書の欄・構成仕訳・導出方法。欄が決まらなければ、推測で当てはめない。
figureValue
    :: Maybe FormField -> Integer -> Account -> (Integer, Integer, Int) -> [EntryId] -> ExportValue
figureValue formField opening account (debit, credit, lineCount) entryIds =
    ValueObject
        [ ("figure_key", text ("account:" <> code account))
        , ("label", text (name account))
        , ("account_code", text (code account))
        , ("account_type", text (T.toLower (T.pack (show (accountType account)))))
        , ("account_type_label", text (accountTypeLabel (accountType account)))
        , ("normal_side_label", text (sideLabel normalSide))
        , ("normal_balance_yen", text (T.show normalBalance))
        , ("opening_yen", text (T.show opening))
        , ("debit_minor", text (T.show debit))
        , ("credit_minor", text (T.show credit))
        , ("net_minor", text (T.show (debit - credit)))
        , ("taxable_base_yen", text "")
        , ("tax_amount_yen", text "")
        , ("deduction_yen", text "")
        , ("currency", text "JPY")
        , ("mapping_status", text (maybe "undecided" (const "mapped") formField))
        , ("form_field", text (maybe "" fieldLabel formField))
        ,
            ( "mapping_status_label"
            , text
                ( maybe
                    "未確定（推測で欄に当てはめていない）"
                    (\field -> fieldLabel field <> "（" <> fieldBasis field <> "）")
                    formField
                )
            )
        , ("needs_review_label", text "なし")
        , ("needs_review_reason", text "")
        ,
            ( "basis"
            , text
                ( "構成仕訳 "
                    <> T.show (length (Set.fromList entryIds))
                    <> "件、明細 "
                    <> T.show lineCount
                    <> "件："
                    <> T.intercalate ";" (map idText (Set.toList (Set.fromList entryIds)))
                )
            )
        ,
            ( "derivation"
            , text "確定仕訳のみ集計。金額は通常残高側を正（借方残高科目は借方−貸方、貸方残高科目は貸方−借方）"
            )
        ,
            ( "basis_detail"
            , ValueObject
                [ ("entry_ids", ValueList (map (text . idText) (Set.toList (Set.fromList entryIds))))
                , ("line_count", integer (fromIntegral lineCount))
                ]
            )
        ]
    where
        normalSide = deriveNormalSide account
        normalBalance = deriveNormalBalance account debit credit
