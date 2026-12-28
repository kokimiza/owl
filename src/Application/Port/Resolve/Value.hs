-- | 値の詰め替え：理由・金額・通貨・内容ハッシュ・勘定科目（Port）。
module Application.Port.Resolve.Value
    ( resolveAccount
    , resolveSubaccount
    , resolveSubaccountCode
    , resolveReason
    , resolveRegistrationNumber
    , resolveAnswers
    , resolveAmount
    , resolveCurrency
    , resolveContentHash
    , resolveDateRange
    , resolveDepartment
    )
where

import Data.Bifunctor (first)
import Data.Foldable (find)
import Data.Map.Strict (Map)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Application.Port.Resolve.Error
import Application.Port.Resolve.Reference.Among (resolveAmong)
import Domain.Book.Account
    ( AccountId
    , ChartState
    , SubaccountId
    , accountId
    , findAccount
    , findAccountByCode
    , subaccountCode
    , subaccountId
    , subaccountsOf
    )
import Domain.Evidence (ContentHash, mkContentHash)
import Domain.LegalRule (Condition (..))
import Domain.Management
    ( ManagementState
    , departmentCode
    , departmentContent
    , departmentId
    , findAllDepartments
    , findDepartmentsKnownAs
    )
import Domain.Management.Tags (DepartmentId)
import Domain.Master.Counterparty (InvoiceRegistrationNumber, mkInvoiceRegistrationNumber)
import Domain.Shared.DateRange (DateRange, mkDateRange)
import Domain.Shared.Id (HasPrefix (..), Kind (..))
import Domain.Shared.Money (Currency (..), Positive, functionalMoney, mkPositive, parseCurrency)
import Domain.Shared.Reason (Reason, mkReason)


resolveAccount :: ChartState -> Text -> Either [RequestError] AccountId
resolveAccount chart code =
    maybe (Left [UnknownAccountCode code]) (Right . accountId) (findAccountByCode (T.strip code) chart)


-- | 補助科目は、親の勘定科目の中のコードで指定する（無効化したものも解決し、使えるかはドメインが判断する）。
resolveSubaccount :: ChartState -> AccountId -> Text -> Text -> Either [RequestError] SubaccountId
resolveSubaccount chart account accountCode code =
    maybe (Left [UnknownSubaccountCode accountCode code]) (Right . subaccountId) $
        find ((== T.strip code) . subaccountCode) . subaccountsOf =<< findAccount account chart


-- | 勘定科目のコードと、その中の補助科目のコード。
resolveSubaccountCode
    :: ChartState -> Text -> Text -> Either [RequestError] (AccountId, SubaccountId)
resolveSubaccountCode chart accountCode code = do
    account <- resolveAccount chart accountCode
    (account,) <$> resolveSubaccount chart account accountCode code


{- | 空の理由は、どの項目が空かを示して拒否する。
| 規則の前提への回答。同じ前提に二度答えたら、どちらも採らずに断る。
-}
resolveAnswers :: [(Text, Bool)] -> Either [RequestError] (Map Condition Bool)
resolveAnswers given = case Map.keys (Map.filter (> (1 :: Int)) times) of
    [] -> Right (Map.fromList [(Condition name, met) | (name, met) <- given])
    repeated -> Left (map DuplicateAnswer repeated)
    where
        times = Map.fromListWith (+) [(name, 1) | (name, _) <- given]


resolveReason :: Text -> Text -> Either [RequestError] Reason
resolveReason field = first (const [EmptyReason field]) . mkReason


-- | 機能通貨（JPY）の正の金額。
resolveAmount :: Integer -> Either [RequestError] Positive
resolveAmount n = first (const [NonPositiveAmount n]) (mkPositive (functionalMoney n))


resolveCurrency :: Text -> Either [RequestError] Currency
resolveCurrency code = first (const [UnsupportedCurrencyCode code]) (parseCurrency code)


resolveContentHash :: Text -> Either [RequestError] ContentHash
resolveContentHash text = first (const [InvalidContentHash text]) (mkContentHash text)


resolveDateRange :: Day -> Day -> Either [RequestError] DateRange
resolveDateRange start end = maybe (Left [InvalidDateRange start end]) Right (mkDateRange start end)


{- | 部門は短縮 ID（@DPT-@）か、コードまたは名称（前後の空白を除いて完全一致）で指定する。
コード・名称を先に探し、同名が複数あれば曖昧として拒否する。
-}
resolveDepartment :: ManagementState -> Text -> Either [RequestError] DepartmentId
resolveDepartment state raw = case findDepartmentsKnownAs raw state of
    []
        | prefix (Proxy @'KDepartment) `T.isPrefixOf` T.toUpper (T.strip raw) ->
            resolveAmong (map departmentId (findAllDepartments state)) (T.strip raw)
        | otherwise -> Left [UnknownDepartment (T.strip raw)]
    [one] -> Right (departmentId one)
    many -> Left [AmbiguousDepartment (T.strip raw) (map (departmentCode . departmentContent) many)]


-- | 適格請求書発行事業者の登録番号（MS7）。
resolveRegistrationNumber :: Text -> Resolving InvoiceRegistrationNumber
resolveRegistrationNumber raw =
    resolved (maybe (Left [InvalidRegistrationNumber raw]) Right (mkInvoiceRegistrationNumber raw))
