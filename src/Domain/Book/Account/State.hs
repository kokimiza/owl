-- | 科目表の状態・イベントと、その反映、木の探索（設計書 6.1.2）。
module Domain.Book.Account.State
    ( ChartState (..)
    , PostabilityStatus (..)
    , AccountEvent (..)
    , emptyChart
    , findAccount
    , findAllAccounts
    , findSubaccount
    , findAccountByCode
    , derivePostability
    , findChildren
    , deriveSubtree
    , deriveAncestry
    , isCodeTaken
    , applyEvent
    , adjustSubaccount
    )
where

import Data.Data (Data)
import Data.Foldable (find)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book.Account.Entity
import Domain.Management.Tags (Axis, AxisRequirement (..))
import Domain.Shared.Reason


newtype ChartState = ChartState (Map AccountId Account)
    deriving stock (Data, Eq, Generic, Show)


data PostabilityStatus = Postable | IsAggregate | IsInactive | UnknownAccount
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
