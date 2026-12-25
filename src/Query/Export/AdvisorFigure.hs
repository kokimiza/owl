-- | 専門家に見せる資料の数字
module Query.Export.AdvisorFigure
    ( advisorFigures
    , figureValue
    )
where

import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Time.Calendar (toGregorian)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Book (BookState, bookChart, bookLedger, bookTax)
import Domain.Book.Account
    ( Account
    , AccountType (Asset, Equity, Income, Liability)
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
    ( EntryId
    , accountingDate
    , amountOn
    , description
    , entryId
    , findPostedEntries
    , journalLines
    , lineAccount
    )
import Domain.Shared.Money (Money (..), minor)
import Domain.Tax
    ( DeductionEligibility (..)
    , TaxAssessmentInput (..)
    , allTaxAssessments
    , needsReview
    , taxAssessmentDeduction
    , taxAssessmentId
    , taxAssessmentInput
    )
import Query.Export.AdvisorDocument
import Query.Export.Document
import Query.Export.JournalWord
import Query.Export.Tax
import Query.Export.Total
import Query.Export.Value
import Query.FilingForm
    ( FilingForm (..)
    , FormField
    , coversYear
    , fieldBasis
    , fieldLabel
    , findFormField
    )

import Domain.Book.Account qualified as Account


{- | 数字の導出：確定仕訳だけを集計し、下書きは要確認に回す。
貸借対照表系の書類は範囲末日時点の残高、損益系は範囲内の増減、
消費税は記録された税務判定の集計（判定がない数字は作らない）。
各数字に構成要素（仕訳 ID・明細数）と導出方法を添える。
-}
advisorFigures :: ExportScope -> AdvisorDocument -> BookState -> [ExportValue]
advisorFigures scope document state = case document of
    AdvisorConsumptionTax -> consumptionFigures
    AdvisorBlueReturn -> balanceFigures <> flowFigures
    AdvisorIncomeExpense -> flowFigures
    AdvisorCorporateStatements -> balanceFigures <> flowFigures
    AdvisorAccountBreakdown -> breakdownFigures
    AdvisorBusinessOverview -> balanceFigures <> flowFigures
    where
        posted = findPostedEntries (bookLedger state)
        inScope entry = inRange scope (accountingDate entry)
        asOf entry = all (accountingDate entry <=) (scopeTo scope)
        openingTotals =
            Map.fromList
                [ (accountId account, totals)
                | (account, totals, _) <- totalsByAccount state (filter beforeScope posted)
                ]
        beforeScope entry = all (accountingDate entry <) (scopeFrom scope)
        accountFigures entries types =
            [ figureValue (formFieldOf account) (openingOf account) account totals entryIds
            | (account, totals, entryIds) <- totalsByAccount state entries
            , accountType account `elem` types
            ]
        openingOf account = case Map.lookup (accountId account) openingTotals of
            Nothing -> 0
            Just (debit, credit, _) -> deriveNormalBalance account debit credit
        -- 欄の対応は、様式が対象とする 1 年分（1 月 1 日から 12 月 31 日）の範囲でだけ付ける
        formFieldOf account
            | document == AdvisorAccountBreakdown =
                findFormField AccountBreakdownForm (accountType account) (name account)
            | otherwise = do
                form <- case document of
                    AdvisorBlueReturn -> Just BlueReturnForm
                    AdvisorIncomeExpense -> Just IncomeExpenseForm
                    _ -> Nothing
                (from, to) <- (,) <$> scopeFrom scope <*> scopeTo scope
                let
                    (year, fromMonth, fromDay) = toGregorian from
                    (toYear, toMonth, toDay) = toGregorian to
                if coversYear year && (fromMonth, fromDay) == (1, 1) && (toYear, toMonth, toDay) == (year, 12, 31)
                    then findFormField form (accountType account) (name account)
                    else Nothing
        balanceFigures =
            accountFigures (filter asOf posted) [Asset, Liability, Equity]
                <> derivedFigures
                <> equityChangeFigures
        flowFigures = accountFigures (filter inScope posted) [Income, Account.Expense]
        breakdownFigures = accountFigures (filter asOf posted) [Asset, Liability, Equity, Income, Account.Expense]
        -- 利益は純資産の科目に記録されないため、貸借を合わせる派生の行として示す
        profitOf entries =
            sum
                [ amountOn Credit line
                | entry <- entries
                , line <- journalLines entry
                , Just account <- [findAccount (lineAccount line) (bookChart state)]
                , accountType account `elem` [Income, Account.Expense]
                ]
        retainedEarnings = profitOf (filter beforeScope posted)
        currentProfit = profitOf (filter inScope posted)
        derivedFigures
            | isNothing (scopeFrom scope) = []
            | otherwise =
                [ derivedFigure "derived:retained-earnings" "繰越利益（期首までの利益）" retainedEarnings retainedEarnings
                , derivedFigure "derived:current-profit" "当期純利益" 0 currentProfit
                ]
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
        equityChangeFigures
            | document /= AdvisorCorporateStatements || isNothing (scopeFrom scope) = []
            | otherwise =
                [ equityChangeFigure
                    ("account:" <> code account)
                    (name account)
                    (openingOf account)
                    (normalOf account totals)
                | (account, totals, _) <- totalsByAccount state (filter asOf posted)
                , accountType account == Equity
                ]
                    <> [ equityChangeFigure "derived:retained-earnings" "繰越利益剰余金" retainedEarnings retainedEarnings
                       , equityChangeFigure "derived:current-profit" "当期純利益" 0 currentProfit
                       ]
                    <> equityChangeDetails
        normalOf account (debit, credit, _) = deriveNormalBalance account debit credit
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
        equityChangeDetails =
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
            | entry <- filter inScope posted
            , (account, change) <- equityChangesOf entry
            , change /= 0
            ]
        equityChangesOf entry =
            Map.elems $
                Map.fromListWith
                    (\(a, x) (_, y) -> (a, x + y))
                    [ (accountId account, (account, amountOn Credit line))
                    | line <- journalLines entry
                    , Just account <- [findAccount (lineAccount line) (bookChart state)]
                    , accountType account == Equity
                    ]
        consumptionFigures =
            [ ValueObject
                [ ("figure_key", text ("tax:" <> category <> ":" <> rate))
                , ("label", text ("消費税判定の集計 " <> categoryLabel category <> " " <> rateLabel rate))
                , ("account_code", ValueNull)
                , ("account_type", text "consumption-tax-assessment")
                , ("account_type_label", text "消費税判定")
                , ("normal_side_label", text "")
                , ("normal_balance_yen", text "")
                , ("debit_minor", text "")
                , ("credit_minor", text "")
                , ("net_minor", text "")
                , ("taxable_base_yen", text (T.show taxableTotal))
                , ("tax_amount_yen", text (T.show taxTotal))
                , ("deduction_yen", text (T.show deductionTotal))
                , ("currency", text "JPY")
                , ("mapping_status", text "undecided")
                , ("mapping_status_label", text "未確定（推測で欄に当てはめていない）")
                ,
                    ( "needs_review_label"
                    , text (if reviewCount > 0 then "要確認" else "なし")
                    )
                ,
                    ( "needs_review_reason"
                    , text
                        ( if reviewCount > 0
                            then "要確認の税務判定が" <> T.show reviewCount <> "件含まれる"
                            else ""
                        )
                    )
                ,
                    ( "basis"
                    , text
                        ( "税務判定 "
                            <> T.show (length ids)
                            <> "件："
                            <> T.intercalate ";" (map idText ids)
                        )
                    )
                ,
                    ( "derivation"
                    , text "記録された税務判定だけを集計（判定がなければ数字を作らない）。課税標準額・消費税額・控除税額は判定に記録された額の合計。対象期間は取引日で判定し、取引日未記録の判定は含めない"
                    )
                ,
                    ( "basis_detail"
                    , ValueObject
                        [ ("assessment_ids", ValueList (map (text . idText) ids))
                        , ("needs_review_count", integer (fromIntegral reviewCount))
                        ]
                    )
                ]
            | ((category, rate), group) <- groupedAssessments
            , let
                taxableTotal = sum [minor amount | a <- group, Just amount <- [taxableAmount (taxAssessmentInput a)]]
                taxTotal = sum [minor amount | a <- group, Just amount <- [taxAmount (taxAssessmentInput a)]]
                deductionTotal =
                    sum
                        [ minor amount
                        | a <- group
                        , amount <- case taxAssessmentDeduction a of
                            DeductionEligible eligible -> [eligible]
                            DeductionPartial _ eligible -> [eligible]
                            _ -> []
                        ]
                ids = map taxAssessmentId group
                reviewCount = length (filter needsReview group)
            ]
        groupedAssessments =
            Map.toList $
                Map.fromListWith
                    (<>)
                    [ (
                          ( taxCategoryCode (taxCategory input)
                          , maybe "rate-unknown" rationalText (taxRate input)
                          )
                      , [assessment]
                      )
                    | assessment <- allTaxAssessments (bookTax state)
                    , let
                        input = taxAssessmentInput assessment
                    , case taxTransactionDay input of
                        Just day -> inRange scope day
                        Nothing -> isNothing (scopeFrom scope) && isNothing (scopeTo scope)
                    ]
        categoryLabel = \case
            "taxable" -> "課税"
            "non-taxable" -> "非課税"
            "not-subject-to-tax" -> "不課税"
            "export-exempt" -> "輸出免税"
            other -> other
        rateLabel rate
            | rate == "1/10" = "税率10%"
            | rate == "2/25" = "税率8%"
            | rate == "rate-unknown" = "税率未記録"
            | otherwise = "税率" <> rate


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
