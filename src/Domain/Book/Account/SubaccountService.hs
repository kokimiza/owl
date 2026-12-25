-- | 補助科目の判断。親の科目を経由してだけ変える（A8・A9）。
module Domain.Book.Account.SubaccountService
    ( addSubaccount
    , changeSubaccount
    , deactivateSubaccount
    , reactivateSubaccount
    , setSubaccountRequirement
    , validateSubaccountNames
    )
where

import Data.Text (Text)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Book.Account.Entity
import Domain.Book.Account.Error
import Domain.Book.Account.State
import Domain.Shared.Reason
import Domain.Shared.Validation


-- | 補助科目を加える。有効な、転記できる科目にだけ付ける。
addSubaccount
    :: Account
    -> SubaccountId
    -> AccountCode
    -> Text
    -> ChartState
    -> Validation [AccountError] AccountEvent
addSubaccount account s c0 n0 chart =
    SubaccountAdded a (Subaccount s c n Active)
        -- 補助科目 ID の重複は全科目を走査する。追加は稀なので索引は持たない。
        <$ ( check (not (any (Map.member s . subaccountsOf) (findAllAccounts chart))) (DuplicateSubaccountId s)
                *> validateSubaccountNames account c n Nothing
                *> check (postable account) (SubaccountOnAggregate a)
                *> check (isActive account) (AccountInactive a)
           )
    where
        a = accountId account
        c = T.strip c0
        n = T.strip n0


changeSubaccount
    :: Account -> Subaccount -> AccountCode -> Text -> Reason -> Validation [AccountError] AccountEvent
changeSubaccount account sub c0 n0 r =
    SubaccountChanged (accountId account) (subaccountId sub) c n r
        <$ validateSubaccountNames account c n (Just (subaccountId sub))
    where
        c = T.strip c0
        n = T.strip n0


-- | 補助科目の使用を止める。指定を求める科目では、有効なものを一つは残す（A9）。
deactivateSubaccount :: Account -> Subaccount -> Reason -> Validation [AccountError] AccountEvent
deactivateSubaccount account sub r =
    SubaccountDeactivated (accountId account) s r
        <$ ( check (subaccountStatus sub == Active) (SubaccountAlreadyInactive s)
                *> check
                    (subaccountRequirement account == Optional || hasActiveSubaccount account (Just s))
                    (RequiredWithoutSubaccounts (accountId account))
           )
    where
        s = subaccountId sub


reactivateSubaccount :: Account -> Subaccount -> Reason -> Validation [AccountError] AccountEvent
reactivateSubaccount account sub r =
    SubaccountReactivated (accountId account) s r
        <$ check (subaccountStatus sub /= Active) (SubaccountAlreadyActive s)
    where
        s = subaccountId sub


-- | 補助科目の指定を求めるか（A9）。有効な補助科目がなければ求められない。
setSubaccountRequirement
    :: Account -> SubaccountRequirement -> Reason -> Validation [AccountError] AccountEvent
setSubaccountRequirement account requirement r =
    SubaccountRequirementChanged a requirement r
        <$ ( check (subaccountRequirement account /= requirement) (SubaccountRequirementUnchanged a)
                *> check
                    (requirement == Optional || hasActiveSubaccount account Nothing)
                    (RequiredWithoutSubaccounts a)
           )
    where
        a = accountId account


-- | 補助科目のコードと名称（A8：コードは親の勘定科目の中で、無効化したものも含めて一意）。
validateSubaccountNames
    :: Account -> AccountCode -> Text -> Maybe SubaccountId -> Validation [AccountError] ()
validateSubaccountNames account c n self =
    check (not (T.null c)) EmptySubaccountCode
        *> check (T.null c || not taken) (DuplicateSubaccountCode (accountId account) c)
        *> check (not (T.null n)) EmptySubaccountName
    where
        taken = any (\x -> subaccountCode x == c && Just (subaccountId x) /= self) (subaccountsOf account)
