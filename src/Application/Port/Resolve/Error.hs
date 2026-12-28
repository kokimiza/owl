{- | リクエストの詰め替えで起きる問題（Port）。

業務規則の違反ではなく、リクエストの値をドメインの値にできないことを表す。
問題はまとめて利用者に示す（設計書 3.6）。
-}
module Application.Port.Resolve.Error
    ( RequestError (..)
    , Resolving
    , resolved
    , lineTaxProblem
    )
where

import Data.Data (Data)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Domain.Shared.Validation (Validation, failure, ok)
import Domain.Tax.LineRateService (LineTaxError (..))


data RequestError
    = UnknownAccountCode Text
    | -- | 勘定科目のコードと、その科目にない補助科目のコード
      UnknownSubaccountCode Text Text
    | UnknownReference Text
    | AmbiguousReference Text [Text]
    | WrongReferenceKind Text
    | MalformedReference Text
    | TooShortReference Text
    | -- | 理由が空。どの項目かを示す
      EmptyReason Text
    | NonPositiveAmount Integer
    | UnsupportedCurrencyCode Text
    | InvalidContentHash Text
    | -- | 開始日が終了日より後
      InvalidDateRange Day Day
    | -- | 翌期を求めたいが、日付がどの会計年度にも入っていない
      DayWithoutFiscalYear Day
    | -- | 適格請求書発行事業者の登録番号の形式（T と 13 桁の数字）でない
      InvalidRegistrationNumber Text
    | -- | 同じ名称の有効な取引先が複数ある。短縮 ID の候補を示す
      AmbiguousCounterpartyName Text [Text]
    | UnknownDepartment Text
    | AmbiguousDepartment Text [Text]
    | -- | 一つの明細で同じ軸に二つ以上の割当。指定した値を示す
      RepeatedAxis Text
    | InvalidTaxAmount Integer
    | -- | 非課税・不課税・輸出免税の明細に税率を指定した
      TaxRateOnUntaxed Rational
    | -- | 登録を確かめた日が、記録する日より後にある
      RegistrationCheckedInFuture Day
    | -- | 指定した税率が、その区分の規則にない。規則にある税率を示す
      TaxRateNotInRules Rational [Rational]
    | InvalidClearingLine Int
    | ClearingRequiresPosted
    | -- | 同じ前提への二つ以上の回答
      DuplicateAnswer Text
    deriving stock (Data, Eq, Show)


-- | 複数の詰め替えの問題をすべて集める。
type Resolving = Validation [RequestError]


resolved :: Either [RequestError] a -> Resolving a
resolved = either failure ok


-- | 明細の消費税を決められない理由。記帳と、後からの確認で共有する。
lineTaxProblem :: LineTaxError -> RequestError
lineTaxProblem = \case
    NegativeTaxAmount amount -> InvalidTaxAmount amount
    RateOnUntaxed rate -> TaxRateOnUntaxed rate
    CheckedInFuture day -> RegistrationCheckedInFuture day
    RateNotInRules rate known -> TaxRateNotInRules rate known
