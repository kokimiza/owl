{- | 明細の分類の値（設計書 6.24.1）。

拠点・部門は型を分けて持ち、利用者の分析軸は 'Map' で持つ。
このモジュールは仕訳・勘定科目から参照されるため、管理会計の集約
（"Domain.Management"）には依存しない。
-}
module Domain.Management.Tags
    ( DimensionId
    , DimensionValueId
    , DepartmentId
    , RecurringId
    , SandboxId
    , BudgetId
    , AllocationId
    , PeriodKey
    , mkPeriodKey
    , periodKeyYear
    , periodKeyMonth
    , periodKeyOfDay
    , periodKeyStart
    , periodKeyEnd
    , shiftPeriodKey
    , Axis (..)
    , AxisRequirement (..)
    , TaxTreatment (..)
    , LineTax (..)
    , taxRateOf
    , calculateTaxAmount
    , taxAmountOf
    , withTaxAmount
    , LineTags (..)
    , emptyLineTags
    , withoutTax
    , hasAxisValue
    , AxisValue (..)
    , axisOf
    , withAxisValue
    , withoutAxis
    , Occurrence (..)
    )
where

import Data.Data (Data)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import Data.Time.Calendar (Day, addGregorianMonthsClip, fromGregorian, toGregorian)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Shared.Id
import Domain.Shared.Month (monthEnd)


type DimensionId = Id 'KDimension


type DimensionValueId = Id 'KDimensionValue


type DepartmentId = Id 'KDepartment


type RecurringId = Id 'KRecurring


type SandboxId = Id 'KSandbox


type BudgetId = Id 'KBudget


type AllocationId = Id 'KAllocation


{- | 予算・配賦の期間（年月）。月は 1..12 で、構成子は公開しない。
設計書 6.24.5・6.24.6 の PeriodKey。
-}
data PeriodKey = PeriodKey Integer Int
    deriving stock (Data, Eq, Generic, Ord, Show)


mkPeriodKey :: Integer -> Int -> Maybe PeriodKey
mkPeriodKey year month
    | 1 <= month && month <= 12 = Just (PeriodKey year month)
    | otherwise = Nothing


periodKeyYear :: PeriodKey -> Integer
periodKeyYear (PeriodKey year _) = year


periodKeyMonth :: PeriodKey -> Int
periodKeyMonth (PeriodKey _ month) = month


periodKeyStart, periodKeyEnd :: PeriodKey -> Day
periodKeyStart (PeriodKey year month) = fromGregorian year month 1
periodKeyEnd = monthEnd . periodKeyStart


-- | 何か月か後（負なら前）の年月。
shiftPeriodKey :: Integer -> PeriodKey -> PeriodKey
shiftPeriodKey months = periodKeyOfDay . addGregorianMonthsClip months . periodKeyStart


periodKeyOfDay :: Day -> PeriodKey
periodKeyOfDay day =
    let
        (year, month, _) = toGregorian day
    in
        PeriodKey year month


-- | 分析軸。拠点・部門は標準の軸で、利用者の軸と独立に割り当てられる。
data Axis = OfficeAxis | DepartmentAxis | CustomAxis DimensionId
    deriving stock (Data, Eq, Generic, Ord, Show)


-- | 勘定科目ごとの割当の要否（MG2）。既定は 'AxisOptional'。
data AxisRequirement = AxisRequired | AxisOptional | AxisNotUsed
    deriving stock (Data, Eq, Generic, Ord, Show)


{- | 明細の消費税の扱い。税率と税額は仕訳帳・入力画面で業務語として示す材料で、
税額の確定計算（申告）は税務の集約が担う。
-}
data TaxTreatment
    = Taxable10
    | Taxable8
    | NonTaxable
    | NotSubjectToTax
    | ExportExempt
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


taxRateOf :: TaxTreatment -> Maybe Rational
taxRateOf = \case
    Taxable10 -> Just (1 / 10)
    Taxable8 -> Just (8 / 100)
    NonTaxable -> Nothing
    NotSubjectToTax -> Nothing
    ExportExempt -> Nothing


data LineTax = LineTax {
    lineTaxTreatment :: TaxTreatment
    , lineTaxInclusive :: Bool
    -- ^ 明細金額が税込か（'True'）税抜か（'False'）
    , lineTaxAmount :: Maybe Integer
    -- ^ 税額。入力がなければ税率から導出して示す
    }
    deriving stock (Data, Eq, Generic, Ord, Show)


-- | 明細金額から税額を導出する（円未満は四捨五入）。非課税などは零。
calculateTaxAmount :: LineTax -> Integer -> Integer
calculateTaxAmount tax amount = case taxRateOf (lineTaxTreatment tax) of
    Nothing -> 0
    Just rate ->
        let
            raw =
                if lineTaxInclusive tax
                    then fromIntegral amount * rate / (1 + rate)
                    else fromIntegral amount * rate
        in
            floor (raw + 1 / 2)


-- | 明細の税額。記録した税額があればそれを、なければ明細金額から導出した額を使う。
taxAmountOf :: LineTax -> Integer -> Integer
taxAmountOf tax amount = fromMaybe (calculateTaxAmount tax amount) (lineTaxAmount tax)


-- | 税額を確かめて補う。負の税額は、その値を失敗として返す。
withTaxAmount :: Integer -> LineTax -> Either Integer LineTax
withTaxAmount amount tax = case lineTaxAmount tax of
    Just stated | stated < 0 -> Left stated
    _ -> Right tax {lineTaxAmount = Just (taxAmountOf tax amount)}


-- | 仕訳明細の分類（MG1）と消費税の扱い。分析軸は金額・勘定科目とは独立（MG5）。
data LineTags = LineTags {
    tagOffice :: Maybe (Id 'KOffice)
    , tagDepartment :: Maybe DepartmentId
    , tagCustom :: Map DimensionId DimensionValueId
    , tagTax :: Maybe LineTax
    }
    deriving stock (Data, Eq, Generic, Ord, Show)


emptyLineTags :: LineTags
emptyLineTags = LineTags Nothing Nothing Map.empty Nothing


-- | 拠点・部門・分析軸だけの割当。予算と配賦の割当に税区分は入らない（設計書 6.24.6）。
withoutTax :: LineTags -> LineTags
withoutTax tags = tags {tagTax = Nothing}


-- | その軸に値が割り当てられているか。
hasAxisValue :: Axis -> LineTags -> Bool
hasAxisValue axis tags = case axis of
    OfficeAxis -> tagOffice tags /= Nothing
    DepartmentAxis -> tagDepartment tags /= Nothing
    CustomAxis dimension -> Map.member dimension (tagCustom tags)


-- | 一つの軸への割当。
data AxisValue
    = OfficeValue (Id 'KOffice)
    | DepartmentValue DepartmentId
    | CustomValue DimensionId DimensionValueId
    deriving stock (Data, Eq, Generic, Ord, Show)


axisOf :: AxisValue -> Axis
axisOf = \case
    OfficeValue _ -> OfficeAxis
    DepartmentValue _ -> DepartmentAxis
    CustomValue dimension _ -> CustomAxis dimension


-- | その軸の割当を置き換える。ほかの軸は変えない（軸は互いに独立。MG5）。
withAxisValue :: AxisValue -> LineTags -> LineTags
withAxisValue value tags = case value of
    OfficeValue office -> tags {tagOffice = Just office}
    DepartmentValue department -> tags {tagDepartment = Just department}
    CustomValue dimension v -> tags {tagCustom = Map.insert dimension v (tagCustom tags)}


-- | その軸を未割当にする。
withoutAxis :: Axis -> LineTags -> LineTags
withoutAxis axis tags = case axis of
    OfficeAxis -> tags {tagOffice = Nothing}
    DepartmentAxis -> tags {tagDepartment = Nothing}
    CustomAxis dimension -> tags {tagCustom = Map.delete dimension (tagCustom tags)}


-- | 定期取引の発生回の識別子（6.24.3）。定期取引と発生日で一意。
data Occurrence = Occurrence {
    occurrenceRecurring :: RecurringId
    , occurrenceDay :: Day
    }
    deriving stock (Data, Eq, Generic, Ord, Show)
