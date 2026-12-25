{- | 返済の条件の入口向け入力（設計書 6.34, FR-SCH-001）。

利息の計算の約束には既定値がない。入力するか、同じ取引先の別の契約を指定して写すかを、必ず選ばせる（DEC-045）。
-}
module Application.Port.Contract.TermsInput
    ( TermsInput (..)
    , ConventionInput (..)
    , RepaymentInput (..)
    , ChangeInput (..)
    , resolveRepayment
    , resolveChange
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Application.Port.Resolve.Error (Resolving, resolved)
import Application.Port.Resolve.Value (resolveAmount)
import Domain.Contract.Schedule
import Domain.Shared.Money (RoundingMethod)


data TermsInput = TermsInput {
    tiSide :: FinancingSide
    , tiCarriedIn :: Bool
    -- ^ 途中からの登録か。'tiOpeningOn' より前の回は記録がない
    , tiOpeningOn :: Day
    , tiPrincipal :: Integer
    , tiRate :: Rational
    , tiRepayment :: RepaymentInput
    , tiDueDates :: DueDateRule
    , tiConvention :: ConventionInput
    }
    deriving stock (Eq, Show)


data ConventionInput
    = StatedConvention InterestConvention
    | -- | 同じ取引先の別の契約から写す（契約の短縮 ID）
      CopiedConvention Text
    deriving stock (Eq, Show)


data RepaymentInput
    = LevelPaymentOf Integer
    | LevelPrincipalOf Integer
    | PrincipalAtMaturity
    deriving stock (Eq, Show)


data ChangeInput
    = NewRate Rational
    | NewRepayment RepaymentInput
    | NewDueDates DueDateRule
    | NewInterest DayCount RoundingMethod
    deriving stock (Eq, Show)


resolveRepayment :: RepaymentInput -> Resolving RepaymentMethod
resolveRepayment = \case
    LevelPaymentOf amount -> LevelPayment <$> resolved (resolveAmount amount)
    LevelPrincipalOf amount -> LevelPrincipal <$> resolved (resolveAmount amount)
    PrincipalAtMaturity -> pure Bullet


resolveChange :: ChangeInput -> Resolving TermsChange
resolveChange = \case
    NewRate rate -> pure (ChangeRate rate)
    NewRepayment repayment' -> ChangeRepayment <$> resolveRepayment repayment'
    NewDueDates rule -> pure (ChangeDueDates rule)
    NewInterest count method -> pure (ChangeInterest count method)
