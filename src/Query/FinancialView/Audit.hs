-- | 監査の表示：仕訳の種類・理由・要確認
module Query.FinancialView.Audit
    ( AuditKind (..)
    , AuditRow (..)
    , auditRows
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Text qualified as T

import Domain.Book (BookState)
import Domain.Book.EntryEvidence
    ( deriveEntryEvidence
    , lacksEvidence
    )
import Domain.Ledger.Journal
    ( EntryId
    , EntryStatus (..)
    , Origin (..)
    , accountingDate
    , debitTotal
    , description
    , entryId
    , entryStatus
    , origin
    , reversedBy
    )
import Domain.Shared.Reason (reasonToText)
import Query.FinancialView.Common


-- 監査表示 ------------------------------------------------------------------

data AuditKind
    = AuditDraft
    | AuditPosted
    | AuditReversed
    | AuditReversal
    | AuditCorrection
    | AuditManual
    | AuditNeedsReview
    deriving stock (Bounded, Enum, Eq, Ord, Show)


data AuditRow = AuditRow {
    auditKind :: AuditKind
    , auditDate :: Day
    , auditEntry :: EntryId
    , auditDescription :: Text
    , auditAmount :: Integer
    , auditEvidenceCount :: Int
    , auditReason :: Maybe Text
    , auditNeedsReview :: Bool
    , auditTechnical :: Text
    -- ^ 詳細ペイン用の技術情報（由来の型など）。前面には出さない
    }
    deriving stock (Eq, Show)


auditRows :: BookState -> [AuditRow]
auditRows state = map rowOf (reverse (allEntries state))
    where
        lacks = lacksEvidence state
        evidenceOf = deriveEntryEvidence state
        rowOf entry =
            AuditRow
                kind
                (accountingDate entry)
                (entryId entry)
                (description entry)
                (debitTotal entry)
                (length (attachedTo (evidenceOf entry)))
                reason
                needsReview
                (T.show (origin entry))
            where
                (kind, reason) = case (entryStatus entry, reversedBy entry, origin entry) of
                    (Draft, _, _) -> (AuditDraft, Nothing)
                    (_, Just _, _) -> (AuditReversed, Nothing)
                    (_, _, ReversalOf _ r) -> (AuditReversal, Just (reasonToText r))
                    (_, _, CorrectionOf _ r _) -> (AuditCorrection, Just (reasonToText r))
                    (_, _, AdjustmentOf _ _) -> (AuditCorrection, Nothing)
                    (_, _, Manual r) -> (AuditManual, Just (reasonToText r))
                    _ -> (AuditPosted, Nothing)
                needsReview = entryStatus entry == Draft || lacks entry
