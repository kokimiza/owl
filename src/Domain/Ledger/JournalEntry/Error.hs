{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE PatternSynonyms #-}

-- | 仕訳の失敗。
module Domain.Ledger.JournalEntry.Error
    ( JournalError (..)
    )
where

import Data.Data (Data)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Domain.Book.Account (AccountId, SubaccountId)
import Domain.Ledger.JournalEntry.Line
import Domain.Management.Tags (Axis, DepartmentId, DimensionId, DimensionValueId)
import Domain.Master.Counterparty (CounterpartyId, CounterpartyProblem)
import Domain.Period.FiscalYear (PeriodId)
import Domain.Shared.Id
import Domain.Shared.Money


data JournalError
    = EntryNotFound EntryId
    | DuplicateEntryId EntryId
    | NotDraft EntryId
    | LineNotFound EntryId Int
    | ReversalOnlyViaReverse
    | OriginKindMismatch
    | NoDebitLine
    | NoCreditLine
    | Unbalanced Money Money
    | UnknownAccountOnLine Int AccountId
    | AggregateAccountOnLine Int AccountId
    | InactiveAccountOnLine Int AccountId
    | -- | 明細の補助科目が明細の勘定科目に属さない（未登録を含む。A9）。
      SubaccountAccountMismatch Int SubaccountId AccountId
    | InactiveSubaccountOnLine Int SubaccountId
    | RequiredSubaccountMissing Int AccountId
    | -- | 新しい転記の明細の取引先が使えない（MS4・J13）。
      CounterpartyUnavailableOnLine Int CounterpartyId CounterpartyProblem
    | OutsideFiscalYears Day
    | PeriodClosed PeriodId
    | DuplicatePostingKey PostingKey EntryId
    | PossibleDuplicate [EntryId]
    | -- | 日付と明細が同じ、有効な仕訳の組でない（FR-JNL-013）
      NotPossibleDuplicates [EntryId]
    | AlreadyDistinguished [EntryId]
    | OpeningNotOnFirstDay Day
    | OpeningExists EntryId
    | NotPosted EntryId
    | AlreadyReversed EntryId EntryId
    | CannotReverseReversal EntryId
    | ReversalBeforeOriginal Day
    | HasActiveClearings EntryId [Id 'KClearing]
    | HasActiveAdjustments EntryId [EntryId]
    | CannotAmendAdjustment EntryId
    | AmendmentBeforeOriginal Day
    | AmendmentOnlyViaCommand
    | CorrectionGroupMismatch [EntryId]
    | NoEffectiveChange
    | -- | 期首の取崩しの日が、仕訳の日より後でない（MG12）。取崩しの日と仕訳の日
      ReversalPlanNotAfterEntry Day Day
    | -- | 期首の取崩しを確定した仕訳は、取崩しを残したまま取り消せない（MG13）。元の仕訳と取崩し
      HasScheduledReversal EntryId EntryId
    | -- | 元の仕訳を取り消したか、予定を取りやめた取崩しの下書き（MG13）。元の仕訳
      ScheduledReversalObsolete EntryId
    | -- | 元の仕訳の貸借を反転したものでなくなった取崩しの下書き（MG12）。元の仕訳
      ScheduledReversalDiffers EntryId
    | -- | 必須の分析軸が欠けた明細（MG2）。明細番号と軸
      RequiredAxisMissing Int Axis
    | -- | 使わない軸に割り当てた明細（MG2）
      AxisNotUsedOnLine Int Axis
    | -- | 会計日に有効でない・使用停止した分析軸の値（MG3）
      DimensionValueUnavailable Int DimensionId DimensionValueId
    | -- | 消費税の記録が、それ自身と矛盾する（税額を伴わない区分の税率、負の税額など）
      InconsistentLineTax Int
    | -- | 会計日に使えない拠点（未登録・開設前・閉鎖後。MG3）
      OfficeUnavailableOnLine Int (Id 'KOffice)
    | -- | 会計日に有効な版で末端でない・開設中でない部門（MG7）
      DepartmentUnavailableOnLine Int DepartmentId
    deriving stock (Data, Eq, Generic, Show)
