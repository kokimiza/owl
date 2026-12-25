-- | 法令の規則の値・出典・効力の期間（設計書 6.19、FR-RUL-001・FR-RUL-002）。
module Domain.LegalRule.Rule
    ( EffectivePeriod (..)
    , Condition (..)
    , RuleException (..)
    , EvaluatorVersion (..)
    , RuleValue (..)
    , DeadlineValue (..)
    , StartRule (..)
    , PeriodBasis (..)
    , Source (..)
    , unknownConditions
    , LegalRule (..)
    , ruleRef
    , isEffectiveOn
    )
where

import Data.Data (Data)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Contract.Purpose (SettlementPurpose)
import Domain.Deadline.Types (DeadlineCategory (..), DueOffset)
import Domain.LegalRule.Applicability
import Domain.LegalRule.Ref
import Domain.Shared.Money (Money (..))


-- | 施行日と適用期間（終了日を含む。終了日のないものは改正まで）。
data EffectivePeriod = EffectivePeriod {
    enactedOn :: Day
    , appliesFrom :: Day
    , appliesUntil :: Maybe Day
    }
    deriving stock (Data, Eq, Generic, Show)


newtype Condition = Condition Text
    deriving stock (Data, Eq, Generic, Ord, Show)


newtype RuleException = RuleException Text
    deriving stock (Data, Eq, Generic, Show)


-- | 評価に用いる処理の版。
newtype EvaluatorVersion = EvaluatorVersion Int
    deriving stock (Data, Eq, Generic, Ord, Show)


data RuleValue
    = -- | 起算日の規則と年数（1 以上）。保存期間（FR-RET-001）
      RetentionPeriod StartRule Int
    | -- | 0 以上 1 以下の割合
      Percentage Rational
    | AmountCap Money
    | -- | 基準期間の売上高の上限など
      Threshold Money
    | -- | 解像度（dpi）・階調など、金額でない下限（1 以上）
      MinimumCount Int
    | Flag Bool
    | -- | 申告・納付・届出の期限（設計書 6.27）。区分は税務系だけ。
      DeadlinePeriod DeadlineValue
    | -- | 支払いを充てる順序（設計書 6.34.3）
      AllocationOrder (NonEmpty SettlementPurpose)
    deriving stock (Data, Eq, Generic, Show)


-- | 期限の規則の値。期限日そのものではなく、課税期間に対する決め方を持つ。
data DeadlineValue = DeadlineValue {
    deadlineValueCategory :: DeadlineCategory
    , deadlineValueOffset :: DueOffset
    , deadlineValueUseExtension :: Bool
    -- ^ 申告期限の延長の月数を加えるか。
    , deadlineValueDeferOnHoliday :: Bool
    -- ^ 休日に当たるとき翌日に繰り延べるか（国税通則法第10条第2項等）。
    }
    deriving stock (Data, Eq, Generic, Show)


{- | 保存期間の起算日の規則（設計書 6.20.5）。登録日からは数えない（FR-RET-001）。

* 'DayAfterInNextYear' m d：基準日（帳簿の閉鎖の日・書類の作成又は受領の日）の属する年の翌年 m 月 d 日の翌日
* 'MonthsAfterPeriodEnd' b n e：基準日の属する期間（b）の末日の翌日から n 月を経過した日。
  e が真なら、確定申告書の提出期限の延長の月数を n に加える
-}
data StartRule
    = DayAfterInNextYear Int Int
    | MonthsAfterPeriodEnd PeriodBasis Int Bool
    deriving stock (Data, Eq, Generic, Show)


-- | 'MonthsAfterPeriodEnd' が数える期間。
data PeriodBasis = BusinessYear | ConsumptionTaxPeriod
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


{- | 出典（FR-RUL-002）。施行日・適用期間・規則の版は規則そのものが持つ。
確認日は一次資料で値を確かめた日（下書きにはない）。
-}
data Source = Source {
    authority :: Text
    , title :: Text
    , url :: Text
    , publishedOn :: Day
    , provision :: Text
    -- ^ 該当する条項
    , verifiedOn :: Maybe Day
    }
    deriving stock (Data, Eq, Generic, Show)


-- | どの規則の前提でもない回答。書き間違えた名前を、答えた前提として記録しないために使う。
unknownConditions :: [LegalRule] -> Map.Map Condition Bool -> [Condition]
unknownConditions rules answers = Map.keys (Map.withoutKeys answers (Set.fromList (concatMap preconditions rules)))


-- | 規則（不変。改正は新しい版）。
data LegalRule = LegalRule {
    ruleId :: RuleId
    , ruleVersion :: RuleVersion
    , ruleName :: Maybe Text
    -- ^ 利用者に示す名前（例：「所得税の確定申告」）。なければ識別子を示す。
    , appliesTo :: Applicability
    , effective :: EffectivePeriod
    , preconditions :: [Condition]
    , value :: RuleValue
    , exceptions :: [RuleException]
    , evaluator :: EvaluatorVersion
    , source :: Source
    , review :: ReviewStatus
    }
    deriving stock (Data, Eq, Generic, Show)


ruleRef :: LegalRule -> LegalRuleRef
ruleRef r = LegalRuleRef (ruleId r) (ruleVersion r) (review r)


isEffectiveOn :: Day -> LegalRule -> Bool
isEffectiveOn d r = appliesFrom (effective r) <= d && maybe True (d <=) (appliesUntil (effective r))
