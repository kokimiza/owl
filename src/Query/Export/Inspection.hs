-- | 完全な税務調査向けの出力（FR-INS-005）
module Query.Export.Inspection
    ( inspectionExport
    , inspectionNotices
    )
where

import Data.Containers.ListUtils (nubOrd)
import Data.List (sortOn)
import Data.Maybe (fromMaybe)
import Data.Text (Text)

import Data.Text qualified as T

import Domain.Asset (allResources)
import Domain.Book
    ( BookState
    , bookAssets
    , bookChart
    , bookClearing
    , bookContracts
    , bookCounterparties
    , bookDecisions
    , bookEvidence
    , bookLegalRules
    , bookMembership
    , bookOffices
    , bookPreservation
    , bookReconciliation
    , bookReports
    , bookStorage
    , bookTax
    )
import Domain.Book.Account (code, findAllAccounts)
import Domain.Clearing (findAllClearings)
import Domain.Contract (findAllContracts)
import Domain.Decision (allDecisions, decisionId)
import Domain.Evidence (evidenceId, findAllEvidence)
import Domain.LegalRule
    ( LegalRule (..)
    , adoptedRuleSets
    , ruleIdText
    , ruleSetRules
    , ruleVersionNumber
    )
import Domain.Master.Counterparty (findAllCounterparties)
import Domain.Master.Office (findAllOffices)
import Domain.Membership (findAllMembers)
import Domain.Preservation (allComplianceAssessments)
import Domain.Reconciliation (allReconciliations)
import Domain.Reporting (allReports)
import Domain.Storage (findLocationsOf, locationId)
import Domain.Tax (allTaxAssessments)
import Query.Export.Aggregate
import Query.Export.Decision
import Query.Export.Document
import Query.Export.Journal
import Query.Export.LegalRule
import Query.Export.Master
import Query.Export.Preservation
import Query.Export.Report
import Query.Export.Review
import Query.Export.Storage
import Query.Export.Tax
import Query.Export.Taxpayer
import Query.Export.Trace
import Query.Export.Value
import Query.Traceability (TraceProjection, projectionBreakdowns)


-- 完全な税務調査向けの出力（FR-INS-005） -----------------------------
--
-- 最小版（`owl compliance export` の電子取引データ一覧と原本）を置き換えず、
-- 同じ出力先に区画を足す（設計書 6.20.8）。ここでは会計記録・税務上の判断・
-- 法定保存の評価・訂正の履歴・監査の証跡を一つの文書にまとめ、原本そのものは
-- 含めない（欠落として明示し、原本は compliance export の一式で渡す）。
-- 判定は規則の版・出典・確認状態を添え、専門家の保証や税務当局の認定のように
-- 表現しない（FR-RUL-006）。要確認の項目は隠さず `needs_review` に並べる。

inspectionExport
    :: ExportFormat -> ExportScope -> BookState -> TraceProjection -> Either ExportError ExportDocument
inspectionExport format scope state projection = do
    refusePartialScope scope
    journal <- journalRows scope state
    case format of
        ExportJson -> pure (document journal)
        ExportText -> pure (document journal) {documentJson = Nothing, documentText = Just (summary journal)}
        other -> Left (UnsupportedExportFormat other)
    where
        (aggregates, withheld) = aggregateExport state
        omissions =
            nubOrd
                ( OmissionEvidenceOriginals
                    : OmissionStorageLocations
                    : withheld
                )
        decisions = sortOn decisionId (allDecisions (bookDecisions state))
        (nodes, edges) = traceValues scope Nothing projection
        reviews = needsReviewItems scope state
        sections journal =
            [ ("book", bookValue state)
            , ("journal", ValueList journal)
            , ("accounts", ValueList (map accountValue accounts))
            , ("counterparties", ValueList (map counterpartyValue counterparties))
            , ("offices", ValueList (map officeValue offices))
            , ("reports", ValueList reports)
            , ("evidence", ValueList (map evidenceValue evidence))
            , ("decisions", ValueList (map (decisionDetailValue state) decisions))
            , ("tax", taxValue state)
            , ("preservation", preservationValue state)
            , ("taxpayer", taxpayerValue state)
            , ("legal_rules", ValueList (map legalRuleValue adoptedRules))
            , ("corrections", correctionsValue scope state)
            ,
                ( "audit_trail"
                , ValueObject [("nodes", ValueList nodes), ("edges", ValueList edges)]
                )
            , ("needs_review", ValueList reviews)
            , ("storage", ValueList (map (storageLocationValue state) locations))
            , ("aggregates", ValueObject aggregates)
            , ("notices", ValueList (map text inspectionNotices))
            ]
        document journal =
            ExportDocument {
                documentKind = "inspection"
                , documentFormat = format
                , documentTable = Nothing
                , documentJson = Just (envelope "inspection" scope omissions (sections journal))
                , documentText = Nothing
                , documentRows = Nothing
                , documentOmissions = omissions
                }
        summary journal =
            T.unlines $
                [ "税務調査向け出力（完全版）"
                , "対象期間：" <> maybe "指定なし" dayText (scopeFrom scope) <> " 〜 " <> maybe "指定なし" dayText (scopeTo scope)
                , "仕訳明細：" <> T.show (length journal) <> "件"
                , "会計判断：" <> T.show (length decisions) <> "件"
                , "証憑：" <> T.show (length evidence) <> "件（原本は含みません）"
                , "税務判定：" <> T.show (length (allTaxAssessments (bookTax state))) <> "件"
                , "法定保存の評価："
                    <> T.show (length (allComplianceAssessments (bookPreservation state)))
                    <> "件"
                , "固定資産：" <> T.show (length (allResources (bookAssets state))) <> "件"
                , "消込：" <> T.show (length (findAllClearings (bookClearing state))) <> "件"
                , "照合：" <> T.show (length (allReconciliations (bookReconciliation state))) <> "件"
                , "契約：" <> T.show (length (findAllContracts (bookContracts state))) <> "件"
                , "原本の保存先：" <> T.show (length locations) <> "件（封をした所在と保管者は含みません）"
                , "構成員：" <> T.show (length (findAllMembers (bookMembership state))) <> "件"
                , "訂正・取消の履歴：" <> T.show (length (correctionEntries scope state)) <> "件"
                , "監査の証跡：記録 " <> T.show (length nodes) <> "件、関係 " <> T.show (length edges) <> "件"
                , "要確認："
                ]
                    <> map (("  - " <>) . reviewLine) reviews
                    <> [ "注記：専門家の保証でも税務当局の認定でもありません。"
                       , "注記：証憑の原本は税務調査向け一式（compliance export）のフォルダにあります。"
                       ]
        reviewLine value = case value of
            ValueObject pairs ->
                T.intercalate
                    " "
                    [ fromMaybe "" (textOf "kind_label" pairs)
                    , fromMaybe "" (textOf "id" pairs)
                    , fromMaybe "" (textOf "reason_label" pairs)
                    ]
            _ -> ""
        textOf key pairs = case lookup key pairs of
            Just (ValueText value) -> Just value
            _ -> Nothing
        accounts = sortOn code (findAllAccounts (bookChart state))
        counterparties = findAllCounterparties (bookCounterparties state)
        offices = findAllOffices (bookOffices state)
        evidence = findAllEvidence (bookEvidence state)
        reports =
            map
                (reportValue (projectionBreakdowns projection) scope state)
                (filter (reportInRange scope) (allReports (bookReports state)))
        locations =
            nubOrdOn
                locationId
                (concatMap (\item -> findLocationsOf (evidenceId item) (bookStorage state)) evidence)
        adoptedRules =
            sortOn
                (\rule -> (ruleIdText (ruleId rule), ruleVersionNumber (ruleVersion rule)))
                (concatMap ruleSetRules (adoptedRuleSets (bookLegalRules state)))


inspectionNotices :: [Text]
inspectionNotices =
    [ "not-an-expert-guarantee"
    , "not-a-tax-authority-certification"
    , "originals-are-in-the-compliance-export-folder"
    ]
