-- | 訂正の履歴と、要確認の項目
module Query.Export.Review
    ( correctionEntries
    , correctionsValue
    , needsReviewItems
    )
where

import Data.List (sortOn)
import Data.Maybe (isJust, isNothing)

import Data.Text qualified as T

import Domain.Book
    ( BookState
    , bookDecisions
    , bookEvidence
    , bookLedger
    , bookLegalRules
    , bookPreservation
    , bookTax
    )
import Domain.Decision (allDecisions, decisionStatus)
import Domain.Evidence (awaitsConfirmation, evidenceId, findAllEvidence)
import Domain.Ledger.Journal
    ( JournalEntry
    , Origin (..)
    , accountingDate
    , entryId
    , findDraftEntries
    , findPostedEntries
    , isCorrective
    , origin
    , reversedBy
    )
import Domain.LegalRule
    ( LegalRule (..)
    , adoptedRuleSets
    , ruleIdText
    , ruleSetRules
    , ruleVersionNumber
    )
import Domain.Preservation (ComplianceAssessment (..), allComplianceAssessments, complianceId)
import Domain.Preservation.Compliance (isUnresolvedResult)
import Domain.Shared.Reason (reasonToText)
import Domain.Tax
    ( TaxAssessmentInput (..)
    , allTaxAssessments
    , needsReview
    , taxAssessmentId
    , taxAssessmentInput
    )
import Query.Export.Decision
import Query.Export.Document
import Query.Export.JournalWord
import Query.Export.Origin
import Query.Export.Preservation
import Query.Export.Value

import Domain.Decision qualified as Decision
import Domain.LegalRule qualified as LegalRule


-- | 訂正・取消の履歴：反対仕訳・訂正・調整の由来と、取り消された仕訳、置き換えられた判断。
correctionEntries :: ExportScope -> BookState -> [JournalEntry]
correctionEntries scope state =
    sortOn
        (\entry -> (accountingDate entry, entryId entry))
        [ entry
        | entry <- findPostedEntries ledger <> findDraftEntries ledger
        , inRange scope (accountingDate entry)
        , isCorrective entry
        ]
    where
        ledger = bookLedger state


correctionsValue :: ExportScope -> BookState -> ExportValue
correctionsValue scope state =
    ValueObject
        [
            ( "entries"
            , ValueList
                [ ValueObject
                    [ ("journal_id", text (idText (entryId entry)))
                    , ("accounting_date", text (dayText (accountingDate entry)))
                    , ("origin_kind", text (originKindCode (origin entry)))
                    , ("related_entry_id", maybeText (idText <$> originRelated (origin entry)))
                    , ("reversed_by_id", maybeText (idText <$> reversedBy entry))
                    , ("reason", maybeText (reasonToText <$> originReason (origin entry)))
                    ]
                | entry <- correctionEntries scope state
                ]
            )
        ,
            ( "decisions"
            , ValueList
                [ decisionDetailValue state decision
                | decision <- allDecisions (bookDecisions state)
                , case decisionStatus decision of
                    Decision.Superseded _ _ -> True
                    Decision.Withdrawn _ -> True
                    _ -> False
                ]
            )
        ]
    where
        originReason = \case
            ReversalOf _ reason -> Just reason
            CorrectionOf _ reason _ -> Just reason
            AdjustmentOf _ _ -> Nothing
            Manual reason -> Just reason
            _ -> Nothing


-- | 要確認のまま残っている項目（隠さない）。専門家向け資料でも先頭に並べる。
needsReviewItems :: ExportScope -> BookState -> [ExportValue]
needsReviewItems scope state =
    taxReviews <> complianceReviews <> draftReviews <> evidenceReviews <> ruleReviews
    where
        item kind identifier reason =
            ValueObject
                [ ("kind", text kind)
                , ("kind_label", text (kindLabel kind))
                , ("id", text identifier)
                , ("reason", text reason)
                , ("reason_label", text (reasonLabel reason))
                ]
        kindLabel = \case
            "tax-assessment" -> "税務判定"
            "compliance-assessment" -> "法定保存の評価"
            "draft-journal" -> "下書き仕訳"
            "evidence" -> "証憑"
            "legal-rule" -> "法令の規則"
            other -> other
        reasonLabel = \case
            "needs-review" -> "要確認のまま残っている"
            "draft-not-posted" -> "下書きのため未確定（集計に含めていない）"
            "unconfirmed-fields" -> "記載事項が未確認"
            "draft-rule" -> "一次資料未確認の規則による判定"
            "transaction-day-missing" -> "取引日が未記録のため対象期間の集計に含めていない"
            other -> other
        taxReviews =
            [ item "tax-assessment" (idText (taxAssessmentId assessment)) reason
            | assessment <- allTaxAssessments (bookTax state)
            , let
                input = taxAssessmentInput assessment
                inPeriod = case taxTransactionDay input of
                    Just day -> inRange scope day
                    Nothing -> False
                bounded = isJust (scopeFrom scope) || isJust (scopeTo scope)
            , (needsReview assessment && (inPeriod || not bounded))
                || (bounded && isNothing (taxTransactionDay input))
            , let
                reason =
                    if bounded && isNothing (taxTransactionDay input)
                        then "transaction-day-missing"
                        else "needs-review"
            ]
        complianceReviews =
            [ item
                "compliance-assessment"
                (idText (complianceId assessment))
                (complianceResultCode (complianceResult assessment))
            | assessment <- allComplianceAssessments (bookPreservation state)
            , isUnresolvedResult (complianceResult assessment)
            ]
        draftReviews =
            [ item "draft-journal" (idText (entryId entry)) "draft-not-posted"
            | entry <- findDraftEntries (bookLedger state)
            , inRange scope (accountingDate entry)
            ]
        evidenceReviews =
            [ item "evidence" (idText (evidenceId evidence)) "unconfirmed-fields"
            | evidence <- findAllEvidence (bookEvidence state)
            , awaitsConfirmation evidence
            ]
        ruleReviews =
            [ item
                "legal-rule"
                (ruleIdText (ruleId rule) <> "@" <> T.show (ruleVersionNumber (ruleVersion rule)))
                "draft-rule"
            | set <- adoptedRuleSets (bookLegalRules state)
            , rule <- ruleSetRules set
            , review rule == LegalRule.Draft
            ]
