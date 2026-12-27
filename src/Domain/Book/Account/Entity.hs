-- | 勘定科目と補助科目の値と、自分の状態だけで決まる性質（設計書 6.1.2、6.1.3）。
module Domain.Book.Account.Entity
    ( AccountId
    , AccountCode
    , AccountType (..)
    , Side (..)
    , opposite
    , isProfitAndLoss
    , AccountStatus (..)
    , Account (..)
    , SubaccountId
    , Subaccount (..)
    , SubaccountRequirement (..)
    , deriveNormalSide
    , requirementFor
    , requiresAssignment
    , deriveNormalBalance
    , isActive
    , hasActiveSubaccount
    )
where

import Data.Data (Data)
import Data.Map.Strict (Map)
import Data.Text (Text)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Management.Tags (Axis, AxisRequirement (..))
import Domain.Shared.Id
import Domain.Shared.Reason


type AccountId = Id 'KAccount


type AccountCode = Text


data AccountType = Asset | Liability | Equity | Income | Expense
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


-- | 損益に含める要素（収益・費用）か。それ以外は貸借対照表に残高を持つ。
isProfitAndLoss :: AccountType -> Bool
isProfitAndLoss = (`elem` [Income, Expense])


-- | 借方・貸方。識別子を持たず値そのものに意味がある値オブジェクト。
data Side = Debit | Credit
    deriving stock (Data, Eq, Generic, Ord, Show)


opposite :: Side -> Side
opposite Debit = Credit
opposite Credit = Debit


data AccountStatus = Active | Inactive Reason
    deriving stock (Data, Eq, Generic, Show)


data Account = Account {
    accountId :: !AccountId
    , code :: !AccountCode
    , name :: !Text
    , accountType :: !AccountType
    , parent :: !(Maybe AccountId)
    , postable :: !Bool
    , contra :: !Bool
    , openItem :: !Bool
    , reconcilable :: !Bool
    , status :: !AccountStatus
    , subaccountsOf :: !(Map SubaccountId Subaccount)
    , subaccountRequirement :: !SubaccountRequirement
    , axisRequirements :: !(Map Axis AxisRequirement)
    -- ^ 分析軸の割当の要否（6.24.1、MG2）。無い軸は 'AxisOptional'
    }
    deriving stock (Data, Eq, Generic, Show)


type SubaccountId = Id 'KSubaccount


-- | 補助科目。コードは親の勘定科目の中で一意（A8）。
data Subaccount = Subaccount {
    subaccountId :: SubaccountId
    , subaccountCode :: AccountCode
    , subaccountName :: Text
    , subaccountStatus :: AccountStatus
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 転記で補助科目の指定を求めるか（A9）。
data SubaccountRequirement = Optional | Required
    deriving stock (Data, Eq, Generic, Show)


deriveNormalSide :: Account -> Side
deriveNormalSide a
    | contra a = opposite base
    | otherwise = base
    where
        base = if accountType a `elem` [Asset, Expense] then Debit else Credit


-- | その軸の割当の要否（MG2）。設定がなければ任意。
requirementFor :: Axis -> Account -> AxisRequirement
requirementFor axis account = Map.findWithDefault AxisOptional axis (axisRequirements account)


-- | 明細に補助科目か分析軸の指定を求める科目か（A9、MG2）。
requiresAssignment :: Account -> Bool
requiresAssignment account =
    subaccountRequirement account == Required || AxisRequired `elem` axisRequirements account


-- | 借方・貸方の合計から、通常残高側を正とした残高を求める。
deriveNormalBalance :: Account -> Integer -> Integer -> Integer
deriveNormalBalance a debit credit = case deriveNormalSide a of
    Debit -> debit - credit
    Credit -> credit - debit


isActive :: Account -> Bool
isActive a = status a == Active


-- | 有効な補助科目があるか（@except@ を除いて）。
hasActiveSubaccount :: Account -> Maybe SubaccountId -> Bool
hasActiveSubaccount account except =
    any (\x -> subaccountStatus x == Active && Just (subaccountId x) /= except) (subaccountsOf account)
