-- | 科目の追加・変更・移動・使用の停止の判断（A1〜A6）。
module Domain.Book.Account.AccountService
    ( NewAccount (..)
    , AccountUsage (..)
    , addAccount
    , validatePlacement
    , validateNames
    , renameAccount
    , moveAccount
    , deactivateAccount
    , reactivateAccount
    , setAxisRequirement
    )
where

import Data.Data (Data)
import Data.Foldable (traverse_)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Book.Account.Entity
import Domain.Book.Account.Error
import Domain.Book.Account.State
import Domain.Management.Tags (Axis, AxisRequirement (..))
import Domain.Shared.Reason
import Domain.Shared.Validation


data NewAccount = NewAccount {
    naCode :: Text
    , naName :: Text
    , naParent :: Maybe AccountId
    , naAccountType :: Maybe AccountType
    , naPostable :: Bool
    , naContra :: Bool
    , naOpenItem :: Bool
    , naReconcilable :: Bool
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 他集約（LedgerState, Clearing）から得る科目の利用状況（A6）。
data AccountUsage = AccountUsage {balanceIsZero :: Bool, hasOpenItems :: Bool}
    deriving stock (Data, Eq, Generic, Show)


-- | 科目を加える。根は要素ごとに一つの集計用の科目で、子は親の要素を引き継ぐ（A2・A3）。
addAccount :: AccountId -> NewAccount -> ChartState -> Validation [AccountError] AccountEvent
addAccount i na chart = added <$> (common *> validatePlacement na chart)
    where
        c = T.strip (naCode na)
        n = T.strip (naName na)
        common = check (isNothing (findAccount i chart)) (DuplicateAccountId i) *> validateNames chart c n Nothing
        added element =
            AccountAdded
                Account {
                    accountId = i
                    , code = c
                    , name = n
                    , accountType = element
                    , parent = naParent na
                    , postable = naPostable na
                    , contra = naContra na
                    , openItem = naOpenItem na
                    , reconcilable = naReconcilable na
                    , status = Active
                    , subaccountsOf = Map.empty
                    , subaccountRequirement = Optional
                    , axisRequirements = Map.empty
                    }


-- | 根か子かで、要素の決まり方と制約が変わる（A2・A3）。
validatePlacement :: NewAccount -> ChartState -> Validation [AccountError] AccountType
validatePlacement na chart = case naParent na of
    Nothing ->
        check (not (naPostable na || naContra na || naOpenItem na || naReconcilable na)) RootMustBeAggregate
            *> case naAccountType na of
                Nothing -> failure [MissingAccountType]
                Just e -> e <$ check (not (any (isRootOf e) (findAllAccounts chart))) (RootExists e)
    Just p ->
        check (isNothing (naAccountType na)) AccountTypeOnlyForRoot
            *> check (naPostable na || not (naOpenItem na || naReconcilable na)) FlagRequiresPostable
            *> case findAccount p chart of
                Nothing -> failure [ParentNotFound p]
                Just pa ->
                    accountType pa
                        <$ (check (not (postable pa)) (ParentIsPostable p) *> check (isActive pa) (ParentInactive p))
    where
        isRootOf e a = isNothing (parent a) && accountType a == e


-- | 科目のコードと名称。コードは科目表の中で一意（A1）。
validateNames
    :: ChartState -> AccountCode -> Text -> Maybe AccountId -> Validation [AccountError] ()
validateNames chart c n self =
    check (not (T.null c)) EmptyCode
        *> check (T.null c || not (isCodeTaken chart c self)) (DuplicateCode c)
        *> check (not (T.null n)) EmptyName


renameAccount
    :: Account -> AccountCode -> Text -> Reason -> ChartState -> Validation [AccountError] AccountEvent
renameAccount a c0 n0 r chart = AccountRenamed (accountId a) c n r <$ validateNames chart c n (Just (accountId a))
    where
        c = T.strip c0
        n = T.strip n0


-- | 科目を別の親へ移す。要素が同じ有効な集計用の科目の下にだけ移せ、循環は作れない。
moveAccount
    :: Account -> AccountId -> Reason -> ChartState -> Validation [AccountError] AccountEvent
moveAccount a p r chart = case (parent a, findAccount p chart) of
    (Nothing, _) -> failure [CannotMoveRoot]
    (_, Nothing) -> failure [ParentNotFound p]
    (Just current, Just pa) ->
        AccountMoved (accountId a) p r
            <$ ( check (current /= p) AlreadyUnderParent
                    *> check (not (postable pa)) (ParentIsPostable p)
                    *> check (isActive pa) (ParentInactive p)
                    *> check (accountType pa == accountType a) (AccountTypeMismatch (accountType a) (accountType pa))
                    *> check (accountId a `notElem` deriveAncestry p chart) CycleDetected
               )


-- | 科目の使用を止める。残高・未消込の明細・有効な子がなければ止められる（A6）。
deactivateAccount
    :: Account -> AccountUsage -> Reason -> ChartState -> Validation [AccountError] AccountEvent
deactivateAccount a usage r chart =
    AccountDeactivated i r
        <$ ( check (isJust (parent a)) CannotDeactivateRoot
                *> check (isActive a) (AlreadyInactive i)
                *> check (balanceIsZero usage) (NonZeroBalance i)
                *> check (not (hasOpenItems usage)) (OpenItemsRemain i)
                *> check (not (any isActive (findChildren i chart))) (HasActiveChildren i)
           )
    where
        i = accountId a


reactivateAccount :: Account -> Reason -> ChartState -> Validation [AccountError] AccountEvent
reactivateAccount a r chart =
    AccountReactivated i r
        <$ ( check (not (isActive a)) (AlreadyActive i)
                *> traverse_ (\p -> check (maybe False isActive (findAccount p chart)) (ParentInactive p)) (parent a)
           )
    where
        i = accountId a


setAxisRequirement
    :: Account -> Axis -> AxisRequirement -> Reason -> Validation [AccountError] AccountEvent
setAxisRequirement a axis requirement r =
    AxisRequirementSet (accountId a) axis requirement r
        <$ check (requirementFor axis a /= requirement) (AxisRequirementUnchanged (accountId a) axis)
