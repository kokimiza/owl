-- | 確定した報告書と表示項目の値（設計書 10.4、FR-EXP-003）。
module Query.Export.Report.Value
    ( reportValue
    , flattenFigure
    )
where

import Data.Set (Set)
import Data.Text (Text)

import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Book (BookState, bookChart)
import Domain.Book.Account (AccountId, code, deriveNormalSide, deriveSubtree, findAccount)
import Domain.Reporting
    ( Figure
    , FinalizedReport
    , ReportBasis (..)
    , ReportRange (..)
    , ReportSpec (..)
    , ReportStatus (..)
    , allContributions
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
import Query.Export.Report.Word
import Query.Export.Value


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
