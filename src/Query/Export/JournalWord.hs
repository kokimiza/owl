-- | 仕訳の区分の語
module Query.Export.JournalWord
    ( entryStatusCode
    , entryKindCode
    , sideCode
    , sideLabel
    , entryStatusLabel
    , entryKindLabel
    , taxTreatmentCode
    , taxTreatmentLabel
    , originKindCode
    , accountTypeLabel
    )
where

import Data.Text (Text)

import Domain.Book.Account (AccountType (Asset, Equity, Income, Liability), Side (..))
import Domain.Ledger.Journal (EntryKind (..), EntryStatus (..), Origin (..))
import Domain.Management.Tags (TaxTreatment)

import Domain.Book.Account qualified as Account
import Domain.Management.Tags qualified as Tags


entryStatusCode :: EntryStatus -> Text
entryStatusCode = \case
    Draft -> "draft"
    Posted -> "posted"


entryKindCode :: EntryKind -> Text
entryKindCode = \case
    Regular -> "regular"
    Opening -> "opening"
    ClosingAdjustment -> "closing-adjustment"
    Reversal -> "reversal"


sideCode :: Side -> Text
sideCode = \case
    Debit -> "debit"
    Credit -> "credit"


sideLabel :: Side -> Text
sideLabel = \case
    Debit -> "借方"
    Credit -> "貸方"


entryStatusLabel :: EntryStatus -> Text
entryStatusLabel = \case
    Draft -> "下書き"
    Posted -> "確定"


entryKindLabel :: EntryKind -> Text
entryKindLabel = \case
    Regular -> "通常"
    Opening -> "期首"
    ClosingAdjustment -> "決算整理"
    Reversal -> "取消"


taxTreatmentCode :: TaxTreatment -> Text
taxTreatmentCode = \case
    Tags.Taxable10 -> "taxable-10"
    Tags.Taxable8 -> "taxable-8"
    Tags.NonTaxable -> "non-taxable"
    Tags.NotSubjectToTax -> "not-subject-to-tax"
    Tags.ExportExempt -> "export-exempt"


taxTreatmentLabel :: TaxTreatment -> Text
taxTreatmentLabel = \case
    Tags.Taxable10 -> "課税10%"
    Tags.Taxable8 -> "課税8%（軽減税率）"
    Tags.NonTaxable -> "非課税"
    Tags.NotSubjectToTax -> "不課税"
    Tags.ExportExempt -> "輸出免税"


originKindCode :: Origin -> Text
originKindCode = \case
    FromDecisions _ -> "decisions"
    Manual _ -> "manual"
    ReversalOf _ _ -> "reversal"
    CorrectionOf _ _ _ -> "correction"
    AdjustmentOf _ _ -> "adjustment"
    OpeningBalance _ -> "opening-balance"
    FromRecurrence _ -> "recurrence"
    ScheduledReversalOf _ -> "scheduled-reversal"
    FromAllocation _ _ -> "allocation"
    FromSchedule _ _ -> "schedule"


accountTypeLabel :: AccountType -> Text
accountTypeLabel = \case
    Asset -> "資産"
    Liability -> "負債"
    Equity -> "純資産"
    Income -> "収益"
    Account.Expense -> "費用"
