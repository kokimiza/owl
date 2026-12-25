-- | 会計方針の新しい版の採用の判断（設計書 6.6）。
module Domain.Policy.AdoptionService
    ( PolicyError (..)
    , adoptPolicyVersion
    , validRule
    )
where

import Data.Data (Data)
import Data.Foldable (find, traverse_)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book.Account (Side (..))
import Domain.Policy.Content
import Domain.Policy.Rule
import Domain.Policy.State
import Domain.Shared.Id (PolicyId, PolicyRef (..))
import Domain.Shared.Money
import Domain.Shared.Reason
import Domain.Shared.Text (isBlank)
import Domain.Shared.Validation


data PolicyError
    = PolicyDateNotIncreasing Day
    | PolicyDateInClosedPeriod Day
    | NegativeCapitalizationThreshold
    | NegativeDefaultResidual
    | -- | 判断規則の不備：条件や行が足りない、または同じ版を二度挙げた（規則 ID）
      InvalidDecisionRule Text
    deriving stock (Data, Eq, Generic, Show)


adoptPolicyVersion
    :: Maybe Day
    -> PolicyState
    -> PolicyId
    -> PolicyContent
    -> Day
    -> Reason
    -> Validation [PolicyError] PolicyVersion
adoptPolicyVersion closedThrough (PolicyState versions) i contents effectiveFrom reason =
    PolicyVersion (PolicyRef i nextVersion) effectiveFrom contents reason
        <$ ( maybe
                (ok ())
                (\closed -> check (effectiveFrom > closed) (PolicyDateInClosedPeriod closed))
                closedThrough
                *> maybe
                    (ok ())
                    (\(latest, _) -> check (effectiveFrom > latest) (PolicyDateNotIncreasing latest))
                    (Map.lookupMax versions)
                *> check (minor (capitalizationThreshold contents) >= 0) NegativeCapitalizationThreshold
                *> check (minor residual >= 0) NegativeDefaultResidual
                *> traverse_
                    (\r -> check (validRule contents r) (InvalidDecisionRule (drId r)))
                    (policyDecisionRules contents)
                *> traverse_ (failure . pure . InvalidDecisionRule) listedTwice
           )
    where
        DepreciationDefaults _ _ residual = depreciationDefaults contents
        -- 同じ版を二度挙げた規則
        listedTwice =
            [ rule
            | ((rule, _), n) <-
                Map.toAscList
                    (Map.fromListWith (+) [((drId r, drVersion r), 1 :: Int) | r <- policyDecisionRules contents])
            , n > 1
            ]
        previous = find belongsToPolicy (map snd (Map.toDescList versions))
        belongsToPolicy version = case versionRef version of PolicyRef policyId _ -> policyId == i
        nextVersion = case versionRef <$> previous of
            Nothing -> 1
            Just (PolicyRef _ n) -> n + 1


-- | 判断規則の検証。処理区分が方針の supported に含まれない規則は受け付けない（6.7.5）。
validRule :: PolicyContent -> DecisionRule -> Bool
validRule contents rule =
    not (isBlank (drId rule))
        && drVersion rule >= 1
        && roTreatment (drPropose rule) `Set.member` supportedTreatments contents
        && not (null (roLines (drPropose rule)))
        && all (\l -> 0 < rltShare l && rltShare l <= 1) (roLines (drPropose rule))
        && shareOf Debit == 1
        && shareOf Credit == 1
        && maybe True (not . isBlank) (rcDescriptionContains (drWhen rule))
        && case (rcMinAmount (drWhen rule), rcMaxAmount (drWhen rule)) of
            (Just lo, Just hi) -> minor lo <= minor hi
            _ -> True
    where
        shareOf side = sum [rltShare l | l <- roLines (drPropose rule), rltSide l == side]
