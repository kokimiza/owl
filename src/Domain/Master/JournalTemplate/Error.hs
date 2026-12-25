-- | 仕訳辞書の判断の失敗（設計書 6.23.4）。
module Domain.Master.JournalTemplate.Error
    ( JournalTemplateError (..)
    )
where

import Data.Data (Data)
import Data.Text (Text)
import GHC.Generics (Generic)

import Domain.Book.Account (AccountId, SubaccountId)
import Domain.Master.Counterparty (CounterpartyId, CounterpartyProblem)
import Domain.Master.JournalTemplate.State
import Domain.Shared.Money (Money (..))


data JournalTemplateError
    = DuplicateJournalTemplateId JournalTemplateId
    | JournalTemplateNotFound JournalTemplateId
    | BlankJournalTemplateName
    | BlankJournalTemplateDescription
    | BlankSearchTerm
    | -- | 重複した検索語（前後の空白を除き、小文字化した形）
      DuplicateSearchTerm Text
    | NoDebitTemplateLine
    | NoCreditTemplateLine
    | -- | 全明細の金額が固定で、借方合計と貸方合計が合わない
      UnbalancedTemplate Money Money
    | JournalTemplateUnchanged JournalTemplateId
    | JournalTemplateAlreadyInactive JournalTemplateId
    | JournalTemplateAlreadyActive JournalTemplateId
    | -- | 明細番号（1 から）と、使えない参照
      UnknownAccountOnTemplateLine Int AccountId
    | AggregateAccountOnTemplateLine Int AccountId
    | InactiveAccountOnTemplateLine Int AccountId
    | SubaccountMismatchOnTemplateLine Int SubaccountId AccountId
    | InactiveSubaccountOnTemplateLine Int SubaccountId
    | RequiredSubaccountMissingOnTemplateLine Int AccountId
    | CounterpartyUnavailableOnTemplateLine Int CounterpartyId CounterpartyProblem
    | -- | 展開（MS8）
      JournalTemplateInactive JournalTemplateId
    | MissingAmountOnTemplateLine Int
    | UnknownAmountLine Int
    | DuplicateAmountLine Int
    deriving stock (Data, Eq, Generic, Show)
