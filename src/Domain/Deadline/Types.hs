{- | 期限の区分と、課税期間に対する期限の決め方（設計書 6.27）。

法令の規則の値（'Domain.LegalRule.RuleValue'）と期限エンジン
（'Domain.Deadline'）の両方から使うため、型だけをここに置く。
法令上の期限日そのものはここにも書かない。値は規則データが持つ。
-}
module Domain.Deadline.Types
    ( DeadlineCategory (..)
    , DueOffset (..)
    , validDueOffset
    )
where

import Data.Data (Data)
import GHC.Generics (Generic)


data DeadlineCategory
    = TaxFiling
    | TaxPayment
    | Notification
    | ContractNotice
    | ContractPayment
    | OtherDeadline
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


{- | 課税期間に対する期限の決め方。法令の値は規則データ側が持つ。

* 'MonthsAfterPeriodEnd' n：期間末日の n か月後の月の末日
  （例：法人税の申告期限は事業年度終了日の翌日から2月以内、という規則を表せる）
* 'FixedDayAfterPeriodEnd' n d：期間末日の属する月の n か月後の月の d 日
  （月の日数を超えれば月末。例：所得税の確定申告は翌年3月15日まで）
* 'DaysAfterPeriodEnd' n：期間末日の n 日後
* 'MonthsAfterPeriodStart' n：期間開始日の属する月の n か月後の月の末日
  （例：法人税の中間申告は開始日以後6月を経過した日から2月以内）
-}
data DueOffset
    = MonthsAfterPeriodEnd Int
    | FixedDayAfterPeriodEnd Int Int
    | DaysAfterPeriodEnd Int
    | MonthsAfterPeriodStart Int
    deriving stock (Data, Eq, Generic, Show)


-- | ずらしの値が使える範囲か（月数・日数は負でなく、日は1〜31）。
validDueOffset :: DueOffset -> Bool
validDueOffset = \case
    MonthsAfterPeriodEnd n -> n >= 0
    FixedDayAfterPeriodEnd n d -> n >= 0 && 1 <= d && d <= 31
    DaysAfterPeriodEnd n -> n >= 0
    MonthsAfterPeriodStart n -> n >= 0
