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
    , rateBasisLabel
    , originKindCode
    , accountTypeLabel
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Domain.Book.Account (AccountType (Asset, Equity, Income, Liability), Side (..))
import Domain.Ledger.Journal (EntryKind (..), EntryStatus (..), Origin (..))
import Domain.LegalRule (LegalRuleRef (..), ruleIdText, ruleVersionNumber)
import Domain.Management.Tags (LineTax (..), RateBasis (..), TaxTreatment, taxRateOf)
import Query.Export.Value (percentText)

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
    Tags.StandardRated -> "standard-rated"
    Tags.ReducedFood -> "reduced-food"
    Tags.ReducedNewspaper -> "reduced-newspaper"
    Tags.NonTaxable -> "non-taxable"
    Tags.NotSubjectToTax -> "not-subject-to-tax"
    Tags.ExportExempt -> "export-exempt"


-- | 区分と使った税率（例：@課税1%（軽減・飲食料品）@）。
taxTreatmentLabel :: LineTax -> Text
taxTreatmentLabel tax = case lineTaxTreatment tax of
    Tags.StandardRated -> "課税" <> rate
    Tags.ReducedFood -> "課税" <> rate <> "（軽減・飲食料品）"
    Tags.ReducedNewspaper -> "課税" <> rate <> "（軽減・新聞）"
    Tags.NonTaxable -> "非課税"
    Tags.NotSubjectToTax -> "不課税"
    Tags.ExportExempt -> "輸出免税"
    where
        rate = foldMap percentText (taxRateOf tax)


-- | 税率の根拠：取引日の規則（識別子と版）か、利用者の指定か。
rateBasisLabel :: RateBasis -> Text
rateBasisLabel = \case
    RateByRule (LegalRuleRef i version _) -> "規則 " <> ruleIdText i <> "@" <> T.show (ruleVersionNumber version)
    RateStated -> "明細で指定（取引日の規則の税率とは異なる）"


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
