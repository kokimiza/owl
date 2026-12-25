-- | 確定報告の出力（FR-EXP-003）
module Query.Export.Report
    ( reportColumns
    , reportExport
    , selectedReports
    , reportInRange
    , reportKindCode
    , reportKindLabel
    , reportStatusLabel
    , reportStatusCode
    , reportValue
    , flattenFigure
    , reportText
    )
where

import Data.Set (Set)
import Data.Text (Text)

import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Book (BookState, bookChart, bookReports)
import Domain.Book.Account (AccountId, code, deriveNormalSide, deriveSubtree, findAccount)
import Domain.Reporting
    ( Figure
    , FinalizedReport
    , ReportBasis (..)
    , ReportId
    , ReportKind (..)
    , ReportRange (..)
    , ReportSpec (..)
    , ReportStatus (..)
    , allContributions
    , allReports
    , approvedOn
    , figureAccount
    , figureAmount
    , figureChildren
    , figureCredit
    , figureDebit
    , figureEffects
    , figureKey
    , figureLabel
    , finalizedDigest
    , finalizedEdition
    , finalizedId
    , finalizedSpec
    , finalizedStatement
    , findReport
    , issuances
    , reportNotes
    , reportTitle
    , statementCurrency
    , statementFigures
    , statementLimitations
    , statementPolicies
    , statementStatus
    )
import Domain.Shared.DateRange (rangeEnd, rangeStart)
import Domain.Shared.Digest (digestAlgorithm, digestHex)
import Domain.Shared.Id (LineId (..), displayPolicyRef)
import Query.Export.Document
import Query.Export.JournalWord
import Query.Export.Value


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


reportExport
    :: ExportFormat
    -> ExportScope
    -> Maybe ReportId
    -> BookState
    -> Either ExportError ExportDocument
reportExport format scope specified state = do
    reports <- selectedReports scope specified state
    let
        values = map (reportValue scope state) reports
        rows = concatMap figureRowsOf values
        omissions = case format of
            ExportJson -> []
            _ -> [OmissionFigureContributions]
    pure
        ExportDocument {
            documentKind = "report"
            , documentFormat = format
            , documentTable = case format of
                ExportCsv -> Just (tableOf reportColumns rows)
                _ -> Nothing
            , documentJson = case format of
                ExportJson ->
                    Just (envelope "report" scope omissions [("reports", ValueList values)])
                _ -> Nothing
            , documentText = case format of
                ExportText -> Just (reportText reports values)
                _ -> Nothing
            , documentRows = Just (length rows)
            , documentOmissions = omissions
            }
    where
        figureRowsOf = \case
            ValueObject pairs -> case lookup "figures" pairs of
                Just (ValueList figures) -> figures
                _ -> []
            _ -> []


selectedReports
    :: ExportScope -> Maybe ReportId -> BookState -> Either ExportError [FinalizedReport]
selectedReports scope specified state = case specified of
    Just reportId -> case findReport reportId (bookReports state) of
        Nothing -> Left (UnknownExportReport reportId)
        Just report
            | reportInRange scope report -> Right [report]
            | otherwise -> Left (ReportNotInScope reportId)
    Nothing ->
        case filter (reportInRange scope) (allReports (bookReports state)) of
            [] -> Left NoFinalizedReport
            reports -> Right reports


reportInRange :: ExportScope -> FinalizedReport -> Bool
reportInRange scope report = case reportRange (finalizedSpec report) of
    AsOfDay day -> inRange scope day
    During range ->
        all (<= rangeEnd range) (scopeFrom scope)
            && all (rangeStart range <=) (scopeTo scope)


reportKindCode :: ReportKind -> Text
reportKindCode = \case
    TrialBalance -> "trial-balance"
    BalanceSheet -> "balance-sheet"
    IncomeStatement -> "income-statement"


reportKindLabel :: ReportKind -> Text
reportKindLabel = \case
    TrialBalance -> "試算表"
    BalanceSheet -> "貸借対照表"
    IncomeStatement -> "損益計算書"


reportStatusLabel :: ReportStatus -> Text
reportStatusLabel = \case
    Final -> "確定"
    Provisional -> "暫定"
    IncludesDrafts -> "下書き含む"


reportStatusCode :: ReportStatus -> Text
reportStatusCode = \case
    Final -> "final"
    Provisional -> "provisional"
    IncludesDrafts -> "includes-drafts"


reportValue :: ExportScope -> BookState -> FinalizedReport -> ExportValue
reportValue scope state report =
    ValueObject
        [ ("id", text (idText (finalizedId report)))
        , ("title", text (reportTitle edition))
        , ("notes", ValueList (map text (reportNotes edition)))
        , ("kind", text (reportKindCode (reportKind spec)))
        , ("status", text (reportStatusCode (statementStatus statement)))
        , ("basis", text (basisCode (reportBasis spec)))
        , ("range", rangeValue (reportRange spec))
        , ("at_tx", text (idText (reportAt spec)))
        , ("specification_version", integer (specificationVersion spec))
        , ("policies", ValueList (map (text . displayPolicyRef) (statementPolicies statement)))
        , ("limitations", ValueList (map text (statementLimitations statement)))
        , ("currency", text (T.show (statementCurrency statement)))
        , ("approved_on", maybeDay (approvedOn report))
        , ("issuances", integer (fromIntegral (length (issuances report))))
        ,
            ( "digest"
            , ValueObject
                [ ("algorithm", text (digestAlgorithm (finalizedDigest report)))
                , ("hex", text (digestHex (finalizedDigest report)))
                ]
            )
        , ("figures", ValueList figures)
        ]
    where
        spec = finalizedSpec report
        statement = finalizedStatement report
        edition = finalizedEdition report
        figures =
            concatMap
                (flattenFigure wantedAccounts state report Nothing 0)
                (statementFigures statement)
        wantedAccounts =
            (`deriveSubtree` bookChart state) <$> scopeAccount scope
        basisCode = \case
            PostedOnly -> "posted-only"
            IncludingDrafts -> "including-drafts"
        rangeValue = \case
            AsOfDay day ->
                ValueObject [("as_of", text (dayText day))]
            During range ->
                ValueObject
                    [ ("from", text (dayText (rangeStart range)))
                    , ("to", text (dayText (rangeEnd range)))
                    ]


-- | 表示行を平らにし、科目フィルタでは一致する行とその祖先だけを残す。
flattenFigure
    :: Maybe (Set AccountId)
    -> BookState
    -> FinalizedReport
    -> Maybe Text
    -> Int
    -> Figure
    -> [ExportValue]
flattenFigure wantedAccounts state report parentKey depth figure
    | not wanted = []
    | otherwise = row : children
    where
        children =
            concatMap
                (flattenFigure wantedAccounts state report (Just (figureKey figure)) (depth + 1))
                (figureChildren figure)
        wanted = case wantedAccounts of
            Nothing -> True
            Just accounts ->
                maybe False (`Set.member` accounts) (figureAccount figure)
                    || not (null children)
        (rangeFrom, rangeTo) = case reportRange (finalizedSpec report) of
            AsOfDay day -> (day, day)
            During range -> (rangeStart range, rangeEnd range)
        account = figureAccount figure >>= \accountId' -> findAccount accountId' (bookChart state)
        row =
            ValueObject
                [ ("report_id", text (idText (finalizedId report)))
                , ("report_title", text (reportTitle (finalizedEdition report)))
                , ("report_kind", text (reportKindCode (reportKind (finalizedSpec report))))
                ,
                    ( "report_status"
                    , text (reportStatusCode (statementStatus (finalizedStatement report)))
                    )
                , ("range_from", text (dayText rangeFrom))
                , ("range_to", text (dayText rangeTo))
                , ("figure_key", text (figureKey figure))
                , ("parent_key", maybeText parentKey)
                , ("depth", integer (fromIntegral depth))
                , ("label", text (figureLabel figure))
                , ("account_id", maybeText (idText <$> figureAccount figure))
                , ("account_code", maybeText (code <$> account))
                , ("amount_minor", text (moneyMinor (figureAmount figure)))
                , ("debit_minor", text (moneyMinor (figureDebit figure)))
                , ("credit_minor", text (moneyMinor (figureCredit figure)))
                , ("currency", text (currencyText (figureAmount figure)))
                ,
                    ( "contribution_line_ids"
                    , ValueList
                        [ text (idText entry <> "/" <> T.show line)
                        | (LineId entry line, _) <- allContributions figure
                        ]
                    )
                ,
                    ( "effect_decision_ids"
                    , ValueList (map (text . idText . fst) (figureEffects figure))
                    )
                , ("report_kind_label", text (reportKindLabel (reportKind (finalizedSpec report))))
                ,
                    ( "report_status_label"
                    , text (reportStatusLabel (statementStatus (finalizedStatement report)))
                    )
                , ("normal_side_label", maybeText (sideLabel . deriveNormalSide <$> account))
                ,
                    ( "needs_review_label"
                    , text
                        ( if statementStatus (finalizedStatement report) == Final
                            then "なし"
                            else "要確認"
                        )
                    )
                ,
                    ( "needs_review_reason"
                    , text
                        ( case statementStatus (finalizedStatement report) of
                            Final -> ""
                            Provisional -> "確定報告ではない（暫定）"
                            IncludesDrafts -> "下書き仕訳を含む"
                        )
                    )
                ,
                    ( "basis"
                    , text
                        ( "構成仕訳明細 "
                            <> T.show (length (allContributions figure))
                            <> "件"
                            <> ( if null (figureEffects figure)
                                    then ""
                                    else "、修正の影響 " <> T.show (length (figureEffects figure)) <> "件"
                               )
                        )
                    )
                ,
                    ( "derivation"
                    , text "金額は通常残高側を正として表示。借方合計・貸方合計は構成仕訳明細の貸借別合計"
                    )
                ]


-- | テキスト形式：ヘッダ（範囲・状態・方針・制約）と表示行（設計書 10.4）。
reportText :: [FinalizedReport] -> [ExportValue] -> Text
reportText reports values =
    T.unlines (concat (zipWith one reports values))
    where
        one report value =
            [ "report: " <> idText (finalizedId report)
            , "title: " <> oneLine (reportTitle (finalizedEdition report))
            , "kind: " <> reportKindCode (reportKind (finalizedSpec report))
            , "status: " <> reportStatusCode (statementStatus (finalizedStatement report))
            , "range: " <> rangeText (reportRange (finalizedSpec report))
            , ( "policies: "
                    <> T.intercalate
                        ", "
                        (map displayPolicyRef (statementPolicies (finalizedStatement report)))
              )
            , "limitations:"
            ]
                <> map
                    (("  - " <>) . oneLine)
                    (statementLimitations (finalizedStatement report))
                <> map figureLine (figuresOf value)
                <> [""]
        figuresOf = \case
            ValueObject pairs -> case lookup "figures" pairs of
                Just (ValueList figures) -> figures
                _ -> []
            _ -> []
        figureLine figure =
            T.replicate (2 * depthOf figure) " "
                <> oneLine (fieldText "label" figure)
                <> " "
                <> fieldText "amount_minor" figure
                <> " "
                <> fieldText "currency" figure
                <> " (debit "
                <> fieldText "debit_minor" figure
                <> ", credit "
                <> fieldText "credit_minor" figure
                <> ")"
        depthOf figure = case fieldOf "depth" figure of
            Just (ValueInteger depth) -> fromIntegral depth
            _ -> 0
        fieldOf key = \case
            ValueObject pairs -> lookup key pairs
            _ -> Nothing
        fieldText key figure = case fieldOf key figure of
            Just (ValueText value) -> value
            _ -> ""
        rangeText = \case
            AsOfDay day -> dayText day
            During range -> dayText (rangeStart range) <> ".." <> dayText (rangeEnd range)
        oneLine = T.unwords . T.words
