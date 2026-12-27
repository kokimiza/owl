{- | 勘定科目（設計書 6.1.2）と、その子エンティティの補助科目（6.1.3）。IFRS の要素を根とする木構造。

'Account'・'Subaccount'・'ChartState' の構成子は公開しない。科目と補助科目の状態を変えられるのは
'decide' が検証して返した 'AccountEvent' を 'applyEvent' することだけである。
補助科目は親の勘定科目を経由してだけ作成・変更・無効化する（A8）。
-}
module Domain.Book.Account
    ( AccountId
    , AccountType (..)
    , isProfitAndLoss
    , Side (..)
    , opposite
    , AccountCode
    , Account
    , accountId
    , code
    , name
    , accountType
    , parent
    , postable
    , contra
    , openItem
    , reconcilable
    , status
    , AccountStatus (..)
    , subaccountsOf
    , subaccountRequirement
    , axisRequirements
    , requirementFor
    , requiresAssignment
    , SubaccountId
    , Subaccount
    , subaccountId
    , subaccountCode
    , subaccountName
    , subaccountStatus
    , SubaccountRequirement (..)
    , findSubaccount
    , deriveNormalSide
    , deriveNormalBalance
    , deriveSubtree
    , ChartState
    , emptyChart
    , findAccount
    , findAccountByCode
    , findAllAccounts
    , PostabilityStatus (..)
    , derivePostability
    , NewAccount (..)
    , AccountUsage (..)
    , AccountCommand (..)
    , AccountEvent (..)
    , AccountError (..)
    , decide
    , commandOf
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Text (Text)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Book.Account.AccountService
import Domain.Book.Account.Entity
import Domain.Book.Account.Error
import Domain.Book.Account.State
import Domain.Book.Account.SubaccountService
import Domain.Management.Tags (Axis, AxisRequirement (..))
import Domain.Shared.Reason
import Domain.Shared.Validation


data AccountCommand
    = AddAccount AccountId NewAccount
    | RenameAccount AccountId AccountCode Text Reason
    | MoveAccount AccountId AccountId Reason
    | DeactivateAccount AccountId Reason
    | ReactivateAccount AccountId Reason
    | AddSubaccount AccountId SubaccountId AccountCode Text
    | ChangeSubaccount AccountId SubaccountId AccountCode Text Reason
    | DeactivateSubaccount AccountId SubaccountId Reason
    | ReactivateSubaccount AccountId SubaccountId Reason
    | SetSubaccountRequirement AccountId SubaccountRequirement Reason
    | SetAxisRequirement AccountId Axis AxisRequirement Reason
    deriving stock (Data, Eq, Generic, Show)


decide
    :: (AccountId -> AccountUsage) -> AccountCommand -> ChartState -> Either [AccountError] AccountEvent
decide usage command chart = case command of
    AddAccount i new -> toEither (addAccount i new chart)
    RenameAccount i c n r -> onAccount i \a -> renameAccount a c n r chart
    MoveAccount i p r -> onAccount i \a -> moveAccount a p r chart
    DeactivateAccount i r -> onAccount i \a -> deactivateAccount a (usage i) r chart
    ReactivateAccount i r -> onAccount i \a -> reactivateAccount a r chart
    SetAxisRequirement i axis requirement r -> onAccount i \a -> setAxisRequirement a axis requirement r
    AddSubaccount i s c n -> onAccount i \a -> addSubaccount a s c n chart
    ChangeSubaccount i s c n r -> onSubaccount i s \a sub -> changeSubaccount a sub c n r
    DeactivateSubaccount i s r -> onSubaccount i s \a sub -> deactivateSubaccount a sub r
    ReactivateSubaccount i s r -> onSubaccount i s \a sub -> reactivateSubaccount a sub r
    SetSubaccountRequirement i requirement r -> onAccount i \a -> setSubaccountRequirement a requirement r
    where
        onAccount i k = toEither (withAccount i k)
        onSubaccount i s k =
            onAccount i \a -> maybe (failure [SubaccountNotFound i s]) (k a) (Map.lookup s (subaccountsOf a))
        withAccount i k = maybe (failure [AccountNotFound i]) k (findAccount i chart)


-- | イベントを記録した操作。記録を受け取ったときに、同じ判断をやり直すために使う。
commandOf :: AccountEvent -> AccountCommand
commandOf = \case
    AccountAdded a ->
        AddAccount
            (accountId a)
            NewAccount {
                naCode = code a
                , naName = name a
                , naParent = parent a
                , naAccountType = maybe (Just (accountType a)) (const Nothing) (parent a)
                , naPostable = postable a
                , naContra = contra a
                , naOpenItem = openItem a
                , naReconcilable = reconcilable a
                }
    AccountRenamed i c n r -> RenameAccount i c n r
    AccountMoved i p r -> MoveAccount i p r
    AccountDeactivated i r -> DeactivateAccount i r
    AccountReactivated i r -> ReactivateAccount i r
    SubaccountAdded i s -> AddSubaccount i (subaccountId s) (subaccountCode s) (subaccountName s)
    SubaccountChanged i s c n r -> ChangeSubaccount i s c n r
    SubaccountDeactivated i s r -> DeactivateSubaccount i s r
    SubaccountReactivated i s r -> ReactivateSubaccount i s r
    SubaccountRequirementChanged i requirement r -> SetSubaccountRequirement i requirement r
    AxisRequirementSet i axis requirement r -> SetAxisRequirement i axis requirement r
