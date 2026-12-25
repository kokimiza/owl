-- | 専門家に見せる資料（FR-RUL-007、設計書 6.19.6）
module Query.Export.Advisor
    ( advisorExport
    , advisorNotices
    , advisorColumns
    , advisorOfficeValue
    , advisorText
    )
where

import Data.Foldable (toList)
import Data.List (sortOn)
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)

import Data.Text qualified as T

import Domain.Book (BookState, bookLegalRules, bookOffices, bookTax)
import Domain.LegalRule
    ( LegalRule (..)
    , adoptedRuleSets
    , ruleIdText
    , ruleSetRules
    , ruleVersionNumber
    )
import Domain.Master.Office
    ( OfficeAddress (..)
    , OfficeInput (..)
    , findAllOffices
    , isPrimary
    , officeContent
    , officeId
    )
import Domain.Tax (TaxAssessmentInput (..), allTaxAssessments, taxAssessmentId, taxAssessmentInput)
import Query.Export.AdvisorDocument
import Query.Export.AdvisorFigure
import Query.Export.Document
import Query.Export.LegalRule
import Query.Export.Review
import Query.Export.Tax
import Query.Export.Taxpayer
import Query.Export.Value

import Domain.Master.Office qualified as Office


advisorExport
    :: ExportFormat
    -> ExportScope
    -> Maybe AdvisorDocument
    -> BookState
    -> Either ExportError ExportDocument
advisorExport format scope specified state = do
    refusePartialScope scope
    case format of
        ExportHledgerFormat -> Left (UnsupportedExportFormat format)
        ExportBeancountFormat -> Left (UnsupportedExportFormat format)
        _ -> pure document
    where
        documentKind' = fromMaybe (defaultAdvisorDocument scope state) specified
        figures = advisorFigures scope documentKind' state
        reviews = needsReviewItems scope state
        omissions = [OmissionAdvisorMapping, OmissionEvidenceOriginals]
        sections =
            [ ("needs_review", ValueList reviews)
            , ("document", text (advisorDocumentCode documentKind'))
            , ("title", text (advisorDocumentTitle documentKind'))
            , ("notices", ValueList (map text advisorNotices))
            , ("taxpayer", taxpayerValue state)
            , ("offices", ValueList (map advisorOfficeValue offices))
            , ("figures", ValueList figures)
            , ("tax_assessments", ValueList (map taxAssessmentValue taxAssessments))
            ,
                ( "legal_rules"
                , ValueList
                    ( map
                        legalRuleValue
                        ( sortOn
                            (\rule -> (ruleIdText (ruleId rule), ruleVersionNumber (ruleVersion rule)))
                            (concatMap ruleSetRules (adoptedRuleSets (bookLegalRules state)))
                        )
                    )
                )
            , ("sources", ValueList (advisorSources documentKind'))
            ]
        document =
            ExportDocument {
                documentKind = "advisor"
                , documentFormat = format
                , documentTable = case format of
                    ExportCsv -> Just (tableOf advisorColumns figures)
                    _ -> Nothing
                , documentJson = case format of
                    ExportJson -> Just (envelope "advisor" scope omissions sections)
                    _ -> Nothing
                , documentText = case format of
                    ExportText -> Just (advisorText scope documentKind' reviews figures)
                    _ -> Nothing
                , documentRows = Just (length figures)
                , documentOmissions = omissions
                }
        offices = findAllOffices (bookOffices state)
        taxAssessments =
            sortOn
                taxAssessmentId
                [ assessment
                | assessment <- allTaxAssessments (bookTax state)
                , case taxTransactionDay (taxAssessmentInput assessment) of
                    Just day -> inRange scope day
                    Nothing -> isNothing (scopeFrom scope) && isNothing (scopeTo scope)
                ]


advisorNotices :: [Text]
advisorNotices =
    [ "not-a-filing-form"
    , "not-an-expert-guarantee"
    , "not-a-tax-authority-certification"
    , "field-mapping-undecided"
    , "optional-export-not-a-condition-of-any-operation"
    ]


advisorColumns :: [(Text, Text)]
advisorColumns =
    [ ("label", "項目")
    , ("account_code", "勘定科目コード")
    , ("account_type_label", "区分")
    , ("normal_side_label", "通常残高側")
    , ("normal_balance_yen", "金額（円）")
    , ("debit_minor", "借方合計（円）")
    , ("credit_minor", "貸方合計（円）")
    , ("net_minor", "借方−貸方（円）")
    , ("taxable_base_yen", "課税標準額（円）")
    , ("tax_amount_yen", "消費税額（円）")
    , ("deduction_yen", "控除税額（円）")
    , ("currency", "通貨")
    , ("needs_review_label", "要確認")
    , ("needs_review_reason", "要確認理由")
    , ("basis", "根拠")
    , ("derivation", "導出方法")
    , ("mapping_status_label", "申告書欄への対応")
    , ("figure_key", "項目キー")
    , ("account_type", "区分コード")
    , ("mapping_status", "対応状態コード")
    ]


advisorOfficeValue :: Office.Office -> ExportValue
advisorOfficeValue office =
    ValueObject
        [ ("id", text (idText (officeId office)))
        , ("name", text (officeName (officeContent office)))
        ,
            ( "address"
            , ValueObject
                [ ("postal_code", maybeText (postalCode address))
                , ("lines", ValueList (map text (toList (addressLines address))))
                ]
            )
        , ("primary", ValueBool (isPrimary office))
        ]
    where
        address = officeAddress (officeContent office)


advisorText :: ExportScope -> AdvisorDocument -> [ExportValue] -> [ExportValue] -> Text
advisorText scope document reviews figures =
    T.unlines $
        [ advisorDocumentTitle document
        , "書類コード：" <> advisorDocumentCode document
        , "対象期間："
            <> maybe "指定なし" dayText (scopeFrom scope)
            <> " 〜 "
            <> maybe "指定なし" dayText (scopeTo scope)
            <> "（貸借対照表系は対象期間終了日時点の残高、損益系は対象期間内の増減、消費税は取引日が対象期間内の判定）"
        , "注記：申告書そのものではなく、専門家の保証・税務当局の認定でもありません。申告書の欄への対応は未確定です。"
        , "要確認：" <> T.show (length reviews) <> "件"
        ]
            <> map reviewLine reviews
            <> ["数字（単位：円、金額は通常残高側を正、申告書欄への対応は未確定）："]
            <> map figureLine figures
    where
        reviewLine = \case
            ValueObject pairs ->
                "  - "
                    <> T.intercalate
                        " "
                        [ fromMaybe "" (textOf "kind" pairs)
                        , fromMaybe "" (textOf "id" pairs)
                        , fromMaybe "" (textOf "reason" pairs)
                        ]
            _ -> "  -"
        figureLine = \case
            ValueObject pairs ->
                "  "
                    <> fromMaybe "" (textOf "account_code" pairs)
                    <> " "
                    <> fromMaybe "" (textOf "label" pairs)
                    <> " 金額 "
                    <> fromMaybe "" (textOf "normal_balance_yen" pairs)
                    <> "円（借方合計 "
                    <> fromMaybe "" (textOf "debit_minor" pairs)
                    <> "円、貸方合計 "
                    <> fromMaybe "" (textOf "credit_minor" pairs)
                    <> "円）"
                    <> ( case textOf "taxable_base_yen" pairs of
                            Just base
                                | not (T.null base) ->
                                    " 課税標準額 "
                                        <> base
                                        <> "円、消費税額 "
                                        <> fromMaybe "" (textOf "tax_amount_yen" pairs)
                                        <> "円、控除税額 "
                                        <> fromMaybe "" (textOf "deduction_yen" pairs)
                                        <> "円"
                            _ -> ""
                       )
            _ -> ""
        textOf key pairs = case lookup key pairs of
            Just (ValueText value) -> Just value
            _ -> Nothing
