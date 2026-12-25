{- | 勘定科目（設計書 6.1.2）と、その子エンティティの補助科目（6.1.3）。IFRS の要素を根とする木構造。

'Account'・'Subaccount'・'ChartState' の構成子は公開しない。科目と補助科目の状態を変えられるのは
'decide' が検証して返した 'AccountEvent' を 'applyEvent' することだけである。
補助科目は親の勘定科目を経由してだけ作成・変更・無効化する（A8）。
-}
module Domain.Book.Account
    ( AccountId
    , AccountType (..)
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
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Foldable (find, traverse_)
import Data.Map.Strict (Map)
import Data.Maybe (isJust, isNothing)
import Data.Set (Set)
import Data.Text (Text)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Management.Tags (Axis, AxisRequirement (..))
import Domain.Shared.Id
import Domain.Shared.Reason
import Domain.Shared.Validation


type AccountId = Id 'KAccount


type AccountCode = Text


data AccountType = Asset | Liability | Equity | Income | Expense
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


-- | 借方・貸方。識別子を持たず値そのものに意味がある値オブジェクト。
data Side = Debit | Credit
    deriving stock (Data, Eq, Generic, Ord, Show)


opposite :: Side -> Side
opposite Debit = Credit
opposite Credit = Debit


data AccountStatus = Active | Inactive Reason
    deriving stock (Data, Eq, Generic, Show)


data Account = Account {
    accountId :: AccountId
    , code :: AccountCode
    , name :: Text
    , accountType :: AccountType
    , parent :: Maybe AccountId
    , postable :: Bool
    , contra :: Bool
    , openItem :: Bool
    , reconcilable :: Bool
    , status :: AccountStatus
    , subaccountsOf :: Map SubaccountId Subaccount
    , subaccountRequirement :: SubaccountRequirement
    , axisRequirements :: Map Axis AxisRequirement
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


newtype ChartState = ChartState (Map AccountId Account)
    deriving stock (Data, Eq, Generic, Show)


data PostabilityStatus = Postable | IsAggregate | IsInactive | UnknownAccount
    deriving stock (Data, Eq, Generic, Show)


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


data AccountEvent
    = AccountAdded Account
    | AccountRenamed AccountId AccountCode Text Reason
    | AccountMoved AccountId AccountId Reason
    | AccountDeactivated AccountId Reason
    | AccountReactivated AccountId Reason
    | SubaccountAdded AccountId Subaccount
    | SubaccountChanged AccountId SubaccountId AccountCode Text Reason
    | SubaccountDeactivated AccountId SubaccountId Reason
    | SubaccountReactivated AccountId SubaccountId Reason
    | SubaccountRequirementChanged AccountId SubaccountRequirement Reason
    | AxisRequirementSet AccountId Axis AxisRequirement Reason
    deriving stock (Data, Eq, Generic, Show)


data AccountError
    = DuplicateAccountId AccountId
    | DuplicateCode AccountCode
    | EmptyCode
    | EmptyName
    | RootExists AccountType
    | MissingAccountType
    | AccountTypeOnlyForRoot
    | RootMustBeAggregate
    | ParentNotFound AccountId
    | ParentIsPostable AccountId
    | ParentInactive AccountId
    | FlagRequiresPostable
    | AccountNotFound AccountId
    | CannotMoveRoot
    | AccountTypeMismatch AccountType AccountType
    | CycleDetected
    | AlreadyUnderParent
    | NonZeroBalance AccountId
    | OpenItemsRemain AccountId
    | HasActiveChildren AccountId
    | CannotDeactivateRoot
    | AlreadyInactive AccountId
    | AlreadyActive AccountId
    | AccountInactive AccountId
    | DuplicateSubaccountId SubaccountId
    | DuplicateSubaccountCode AccountId AccountCode
    | EmptySubaccountCode
    | EmptySubaccountName
    | SubaccountOnAggregate AccountId
    | SubaccountNotFound AccountId SubaccountId
    | SubaccountAlreadyInactive SubaccountId
    | SubaccountAlreadyActive SubaccountId
    | RequiredWithoutSubaccounts AccountId
    | SubaccountRequirementUnchanged AccountId
    | AxisRequirementUnchanged AccountId Axis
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


emptyChart :: ChartState
emptyChart = ChartState Map.empty


findAccount :: AccountId -> ChartState -> Maybe Account
findAccount i (ChartState m) = Map.lookup i m


findAllAccounts :: ChartState -> [Account]
findAllAccounts (ChartState m) = Map.elems m


-- | 親の勘定科目の下の補助科目。親が違えば見つからない。
findSubaccount :: AccountId -> SubaccountId -> ChartState -> Maybe Subaccount
findSubaccount a s chart = findAccount a chart >>= Map.lookup s . subaccountsOf


findAccountByCode :: AccountCode -> ChartState -> Maybe Account
findAccountByCode c (ChartState m) = find ((== c) . code) (Map.elems m)


-- | 転記先として使えるか（J4, A3）。
derivePostability :: AccountId -> ChartState -> PostabilityStatus
derivePostability i chart = case findAccount i chart of
    Nothing -> UnknownAccount
    Just a
        | not (isActive a) -> IsInactive
        | not (postable a) -> IsAggregate
        | otherwise -> Postable


-- | 借方・貸方の合計から、通常残高側を正とした残高を求める。
deriveNormalBalance :: Account -> Integer -> Integer -> Integer
deriveNormalBalance a debit credit = case deriveNormalSide a of
    Debit -> debit - credit
    Credit -> credit - debit


isActive :: Account -> Bool
isActive a = status a == Active


findChildren :: AccountId -> ChartState -> [Account]
findChildren i (ChartState m) = filter ((== Just i) . parent) (Map.elems m)


-- | i 自身と、その子孫のすべて。
deriveSubtree :: AccountId -> ChartState -> Set AccountId
deriveSubtree root (ChartState m) = go (Set.singleton root) [root]
    where
        children = Map.fromListWith (<>) [(p, [accountId a]) | a <- Map.elems m, Just p <- [parent a]]
        go seen = \case
            [] -> seen
            next : rest ->
                let
                    fresh = filter (`Set.notMember` seen) (Map.findWithDefault [] next children)
                in
                    go (foldr Set.insert seen fresh) (rest <> fresh)


-- | i 自身と、その祖先を根まで。
deriveAncestry :: AccountId -> ChartState -> [AccountId]
deriveAncestry i chart = i : maybe [] (\a -> maybe [] (`deriveAncestry` chart) (parent a)) (findAccount i chart)


isCodeTaken :: ChartState -> AccountCode -> Maybe AccountId -> Bool
isCodeTaken chart c self = maybe False ((/= self) . Just . accountId) (findAccountByCode c chart)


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


-- | 検証済みのイベントを反映する。検証はしない（設計書 4.3 規則1）。
applyEvent :: ChartState -> AccountEvent -> ChartState
applyEvent (ChartState m) ev = ChartState $ case ev of
    AccountAdded a -> Map.insert (accountId a) a m
    AccountRenamed i c n _ -> Map.adjust (\a -> a {code = c, name = n}) i m
    AccountMoved i p _ -> Map.adjust (\a -> a {parent = Just p}) i m
    AccountDeactivated i r -> Map.adjust (\a -> a {status = Inactive r}) i m
    AccountReactivated i _ -> Map.adjust (\a -> a {status = Active}) i m
    SubaccountAdded a sub -> Map.adjust (\x -> x {subaccountsOf = Map.insert (subaccountId sub) sub (subaccountsOf x)}) a m
    SubaccountChanged a s c n _ -> adjustSubaccount a s (\x -> x {subaccountCode = c, subaccountName = n}) m
    SubaccountDeactivated a s r -> adjustSubaccount a s (\x -> x {subaccountStatus = Inactive r}) m
    SubaccountReactivated a s _ -> adjustSubaccount a s (\x -> x {subaccountStatus = Active}) m
    SubaccountRequirementChanged a requirement _ -> Map.adjust (\x -> x {subaccountRequirement = requirement}) a m
    AxisRequirementSet a axis requirement _ -> Map.adjust (\x -> x {axisRequirements = Map.insert axis requirement (axisRequirements x)}) a m


adjustSubaccount
    :: AccountId
    -> SubaccountId
    -> (Subaccount -> Subaccount)
    -> Map AccountId Account
    -> Map AccountId Account
adjustSubaccount a s f = Map.adjust (\x -> x {subaccountsOf = Map.adjust f s (subaccountsOf x)}) a


-- | 補助科目のコードと名称（A8：コードは親の勘定科目の中で、無効化したものも含めて一意）。
validateSubaccountNames
    :: Account -> AccountCode -> Text -> Maybe SubaccountId -> Validation [AccountError] ()
validateSubaccountNames account c n self =
    check (not (T.null c)) EmptySubaccountCode
        *> check (T.null c || not taken) (DuplicateSubaccountCode (accountId account) c)
        *> check (not (T.null n)) EmptySubaccountName
    where
        taken = any (\x -> subaccountCode x == c && Just (subaccountId x) /= self) (subaccountsOf account)


-- | 有効な補助科目があるか（@except@ を除いて）。
hasActiveSubaccount :: Account -> Maybe SubaccountId -> Bool
hasActiveSubaccount account except =
    any (\x -> subaccountStatus x == Active && Just (subaccountId x) /= except) (subaccountsOf account)
