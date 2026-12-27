-- | 帳簿に採用した会計方針とその有効日・版（設計書 6.6、付録B）。
module Domain.Policy
    ( Treatment (..)
    , FrameworkRef (..)
    , ComplianceClaim (..)
    , policyFramework
    , complianceClaim
    , MeasurementBasis (..)
    , StandardRef (..)
    , DepreciationMethod (..)
    , DepreciationStart (..)
    , DepreciationDefaults (..)
    , EvidenceRule (..)
    , PolicyTransition (..)
    , PolicyContent (..)
    , policyDecisionRules
    , Side (..)
    , RuleCondition (..)
    , RuleLineTemplate (..)
    , RuleOutcome (..)
    , DecisionRule (..)
    , RuleInput (..)
    , ProposedDecision (..)
    , RuleApplication (..)
    , applyRules
    , defaultPolicyId
    , defaultPolicyContent
    , PolicyVersion
    , versionRef
    , versionContent
    , versionEffectiveFrom
    , versionReason
    , PolicyState
    , emptyPolicyState
    , findPolicyVersion
    , allPolicyVersions
    , applicablePolicy
    , contentInForce
    , policyVersionsDuring
    , policyHistory
    , PolicyCommand (..)
    , PolicyEvent (..)
    , PolicyError (..)
    , decide
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Domain.Book.Account (Side (..))
import Domain.Policy.AdoptionService
import Domain.Policy.Content
import Domain.Policy.Rule
import Domain.Policy.RuleService
import Domain.Policy.State
import Domain.Shared.Id (PolicyId, defaultPolicyId)
import Domain.Shared.Reason
import Domain.Shared.Validation


data PolicyCommand = AdoptPolicyVersion PolicyId PolicyContent Day Reason
    deriving stock (Data, Eq, Generic, Show)


decide :: Maybe Day -> PolicyCommand -> PolicyState -> Either [PolicyError] [PolicyEvent]
decide closedThrough (AdoptPolicyVersion i contents effectiveFrom reason) state =
    (: []) . PolicyVersionAdopted
        <$> toEither (adoptPolicyVersion closedThrough state i contents effectiveFrom reason)
