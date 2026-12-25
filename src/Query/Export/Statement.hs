-- | 税務調査向け一式に同梱する、人が読む表
module Query.Export.Statement
    ( statementTables
    )
where

import Data.List (sortOn)
import Data.Maybe (isNothing)
import Data.Text (Text)

import Data.Text qualified as T

import Domain.Book (BookState, bookChart, bookCounterparties, bookLedger, bookManagement)
import Domain.Book.Account
    ( AccountType (Asset, Equity, Income, Liability)
    , Side (..)
    , accountId
    , accountType
    , code
    , deriveNormalBalance
    , deriveNormalSide
    , findAccount
    , name
    )
import Domain.Ledger.Journal
    ( accountingDate
    , amountOn
    , description
    , entryId
    , findPostedEntries
    , journalLines
    , lineAccount
    , lineAmount
    , lineCounterparty
    , lineNo
    , lineSide
    )
import Domain.Management (effectiveTags)
import Domain.Management.Tags (LineTags (..), LineTax (..))
import Domain.Master.Counterparty (CounterpartyInput (..), counterpartyContent, findCounterparty)
import Domain.Shared.Money (Money (..), minor, toMoney)
import Query.Export.Document
import Query.Export.Journal
import Query.Export.JournalWord
import Query.Export.Total
import Query.Export.Value

import Domain.Book.Account qualified as Account


-- 税務調査向け一式に同梱する人間向けの表 -----------------------------------
--
-- 仕訳帳・総勘定元帳・試算表・貸借対照表・損益計算書を、対象期間で
-- 一貫して組み立てる。貸借対照表は対象期間終了日時点、損益計算書は
-- 対象期間内、試算表は対象期間終了日時点の借方・貸方合計と残高。
-- 金額は通常残高側を正とする。

statementTables :: ExportScope -> BookState -> Either ExportError [(Text, ExportTable)]
statementTables scope state = do
    journal <- journalRows scope state
    pure
        [ ("01_仕訳帳.csv", tableOf journalColumns journal)
        , ("02_総勘定元帳.csv", tableOf ledgerColumns ledgerRows)
        , ("03_試算表.csv", tableOf trialColumns trialRows)
        ,
            ( "04_貸借対照表.csv"
            , tableOf
                statementColumns
                (statementRows [Asset, Liability, Equity] asOfEntries <> derivedStatementRows)
            )
        , ("05_損益計算書.csv", tableOf statementColumns (statementRows [Income, Account.Expense] inPeriodEntries))
        ]
    where
        posted = findPostedEntries (bookLedger state)
        asOfEntries =
            [entry | entry <- posted, all (accountingDate entry <=) (scopeTo scope)]
        inPeriodEntries = [entry | entry <- posted, inRange scope (accountingDate entry)]
        ledgerColumns =
            [ ("account_code", "勘定科目コード")
            , ("account_name", "勘定科目名")
            , ("accounting_date", "会計日")
            , ("journal_id", "仕訳ID")
            , ("description", "摘要")
            , ("counterparty_name", "取引先名")
            , ("debit_amount_yen", "借方金額（円）")
            , ("credit_amount_yen", "貸方金額（円）")
            , ("running_balance_yen", "残高（円）")
            , ("normal_side_label", "通常残高側")
            , ("tax_treatment_label", "消費税区分")
            , ("evidence_file_names", "証憑ファイル名")
            , ("derivation", "導出方法")
            ]
        ledgerRows =
            concatMap accountLedgerRows (totalsByAccount state inPeriodEntries)
            where
                accountLedgerRows (account, _, _) =
                    snd (foldl' step (0, []) linesOfAccount)
                    where
                        linesOfAccount =
                            sortOn
                                (\(entry, line) -> (accountingDate entry, entryId entry, lineNo line))
                                [ (entry, line)
                                | entry <- inPeriodEntries
                                , line <- journalLines entry
                                , lineAccount line == accountId account
                                ]
                        normal = deriveNormalSide account
                        step (balance, rows) (entry, line) =
                            let
                                amount = minor (toMoney (lineAmount line))
                                balance' = balance + amountOn normal line
                                counterpartyLabel = do
                                    counterpartyId' <- lineCounterparty line
                                    counterparty <-
                                        findCounterparty counterpartyId' (bookCounterparties state)
                                    pure (counterpartyName (counterpartyContent counterparty))
                                tags = effectiveTags (bookManagement state) entry line
                            in
                                ( balance'
                                , rows
                                    <> [ ValueObject
                                            [ ("account_code", text (code account))
                                            , ("account_name", text (name account))
                                            , ("accounting_date", text (dayText (accountingDate entry)))
                                            , ("journal_id", text (idText (entryId entry)))
                                            , ("description", text (description entry))
                                            , ("counterparty_name", maybeText counterpartyLabel)
                                            ,
                                                ( "debit_amount_yen"
                                                , if lineSide line == Debit then text (T.show amount) else text ""
                                                )
                                            ,
                                                ( "credit_amount_yen"
                                                , if lineSide line == Credit then text (T.show amount) else text ""
                                                )
                                            , ("running_balance_yen", text (T.show balance'))
                                            , ("normal_side_label", text (sideLabel normal))
                                            ,
                                                ( "tax_treatment_label"
                                                , maybeText (taxTreatmentLabel . lineTaxTreatment <$> tagTax tags)
                                                )
                                            , ("evidence_file_names", text "")
                                            ,
                                                ( "derivation"
                                                , text "対象期間内の確定仕訳を会計日順に並べ、残高は通常残高側を正として累計（期首残高は含まない）"
                                                )
                                            ]
                                       ]
                                )
        trialColumns =
            [ ("account_code", "勘定科目コード")
            , ("account_name", "勘定科目名")
            , ("account_type_label", "区分")
            , ("normal_side_label", "通常残高側")
            , ("debit_total_yen", "借方合計（円）")
            , ("credit_total_yen", "貸方合計（円）")
            , ("balance_yen", "残高（円）")
            , ("basis", "根拠")
            , ("derivation", "導出方法")
            ]
        trialRows =
            [ ValueObject
                [ ("account_code", text (code account))
                , ("account_name", text (name account))
                , ("account_type_label", text (accountTypeLabel (accountType account)))
                , ("normal_side_label", text (sideLabel (deriveNormalSide account)))
                , ("debit_total_yen", text (T.show debit))
                , ("credit_total_yen", text (T.show credit))
                ,
                    ( "balance_yen"
                    , text
                        ( T.show
                            ( case deriveNormalSide account of
                                Debit -> debit - credit
                                Credit -> credit - debit
                            )
                        )
                    )
                ,
                    ( "basis"
                    , text ("構成仕訳明細 " <> T.show lineCount <> "件")
                    )
                ,
                    ( "derivation"
                    , text "対象期間終了日時点までの確定仕訳の借方・貸方合計。残高は通常残高側を正"
                    )
                ]
            | (account, (debit, credit, lineCount), _) <- totalsByAccount state asOfEntries
            ]
        statementColumns =
            [ ("account_code", "勘定科目コード")
            , ("account_name", "勘定科目名")
            , ("account_type_label", "区分")
            , ("normal_side_label", "通常残高側")
            , ("amount_yen", "金額（円）")
            , ("debit_total_yen", "借方合計（円）")
            , ("credit_total_yen", "貸方合計（円）")
            , ("basis", "根拠")
            , ("derivation", "導出方法")
            ]
        -- 利益は純資産の科目に記録されないため、貸借を合わせる派生の行として示す
        derivedStatementRows
            | isNothing (scopeFrom scope) = []
            | otherwise =
                [ derivedRow "繰越利益（期首までの利益）" (profitOf (filter beforeScope posted))
                , derivedRow "当期純利益" (profitOf inPeriodEntries)
                ]
            where
                beforeScope entry = all (accountingDate entry <) (scopeFrom scope)
                profitOf entries =
                    sum
                        [ amountOn Credit line
                        | entry <- entries
                        , line <- journalLines entry
                        , Just account <- [findAccount (lineAccount line) (bookChart state)]
                        , accountType account `elem` [Income, Account.Expense]
                        ]
                derivedRow label amount =
                    ValueObject
                        [ ("account_code", text "")
                        , ("account_name", text label)
                        , ("account_type_label", text "純資産")
                        , ("normal_side_label", text "貸方")
                        , ("amount_yen", text (T.show amount))
                        , ("debit_total_yen", text "")
                        , ("credit_total_yen", text "")
                        , ("basis", text "収益と費用の確定仕訳から導出")
                        , ("derivation", text "対象期間終了日時点の残高。金額は通常残高側を正")
                        ]
        statementRows types entries =
            [ ValueObject
                [ ("account_code", text (code account))
                , ("account_name", text (name account))
                , ("account_type_label", text (accountTypeLabel (accountType account)))
                , ("normal_side_label", text (sideLabel normal))
                ,
                    ( "amount_yen"
                    , text
                        (T.show (deriveNormalBalance account debit credit))
                    )
                , ("debit_total_yen", text (T.show debit))
                , ("credit_total_yen", text (T.show credit))
                , ("basis", text ("構成仕訳明細 " <> T.show lineCount <> "件"))
                ,
                    ( "derivation"
                    , text
                        ( if types == [Asset, Liability, Equity]
                            then "対象期間終了日時点の残高。金額は通常残高側を正"
                            else "対象期間内の増減。金額は通常残高側を正"
                        )
                    )
                ]
            | (account, (debit, credit, lineCount), _) <- totalsByAccount state entries
            , accountType account `elem` types
            , let
                normal = deriveNormalSide account
            ]
