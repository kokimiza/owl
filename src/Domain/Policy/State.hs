-- | 会計方針の版の状態・イベントと、日で決まる適用（設計書 6.6）。
module Domain.Policy.State
    ( PolicyVersion (..)
    , versionRef
    , versionContent
    , versionEffectiveFrom
    , versionReason
    , PolicyState (..)
    , emptyPolicyState
    , findPolicyVersion
    , allPolicyVersions
    , applicablePolicy
    , contentInForce
    , policyVersionsDuring
    , policyHistory
    , PolicyEvent (..)
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Foldable (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Policy.Content
import Domain.Shared.DateRange (DateRange, containsDay, rangeStart)
import Domain.Shared.Id (PolicyRef (..))
import Domain.Shared.Reason


data PolicyVersion = PolicyVersion PolicyRef Day PolicyContent Reason
    deriving stock (Data, Eq, Generic, Show)


versionRef :: PolicyVersion -> PolicyRef
versionRef (PolicyVersion ref _ _ _) = ref


versionContent :: PolicyVersion -> PolicyContent
versionContent (PolicyVersion _ _ contents _) = contents


versionEffectiveFrom :: PolicyVersion -> Day
versionEffectiveFrom (PolicyVersion _ date _ _) = date


versionReason :: PolicyVersion -> Reason
versionReason (PolicyVersion _ _ _ reason) = reason


newtype PolicyState = PolicyState (Map Day PolicyVersion)
    deriving stock (Data, Eq, Generic, Show)


emptyPolicyState :: PolicyState
emptyPolicyState = PolicyState Map.empty


findPolicyVersion :: PolicyRef -> PolicyState -> Maybe PolicyVersion
findPolicyVersion ref (PolicyState versions) = find ((== ref) . versionRef) versions


-- | 採用した方針の全版（有効日の順）。説明系の読み取りモデルが使う。
allPolicyVersions :: PolicyState -> [PolicyVersion]
allPolicyVersions (PolicyState versions) = Map.elems versions


applicablePolicy :: Day -> PolicyState -> Maybe PolicyVersion
applicablePolicy date (PolicyState versions) = snd <$> Map.lookupLE date versions


-- | その日に適用される方針の内容。採用した版がまだなければ既定の内容。新しい版は、変えない項目をここから引き継ぐ。
contentInForce :: Day -> PolicyState -> PolicyContent
contentInForce date = maybe defaultPolicyContent versionContent . applicablePolicy date


policyVersionsDuring :: DateRange -> PolicyState -> [PolicyVersion]
policyVersionsDuring range (PolicyState versions) =
    maybe [] (pure . snd) (Map.lookupLE start versions)
        <> [version | (date, version) <- Map.toList versions, date > start, containsDay range date]
    where
        start = rangeStart range


{- | 今の状態と、版を採用する前の、それぞれの状態（新しい順）。版は適用開始日の順にしか採用できない。

並行した採用を知らない人が見た方針を、求め直すのに使う。
-}
policyHistory :: PolicyState -> NonEmpty PolicyState
policyHistory state@(PolicyState versions) =
    state :| [PolicyState (fst (Map.split date versions)) | (date, _) <- Map.toDescList versions]


newtype PolicyEvent = PolicyVersionAdopted PolicyVersion
    deriving stock (Data, Eq, Generic, Show)


applyEvent :: PolicyState -> PolicyEvent -> PolicyState
applyEvent (PolicyState versions) (PolicyVersionAdopted version) =
    PolicyState (Map.insert (versionEffectiveFrom version) version versions)
