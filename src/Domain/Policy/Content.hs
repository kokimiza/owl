-- | 会計方針の内容と既定の方針（設計書 6.6）。
module Domain.Policy.Content
    ( FrameworkRef (..)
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
    , defaultPolicyContent
    , policyDecisionRules
    )
where

import Data.Data (Data)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Policy.Rule
import Domain.Shared.Money


data FrameworkRef = FullIFRS
    deriving stock (Data, Eq, Generic, Show)


data ComplianceClaim = NotClaimed
    deriving stock (Data, Eq, Generic, Show)


policyFramework :: FrameworkRef
policyFramework = FullIFRS


complianceClaim :: ComplianceClaim
complianceClaim = NotClaimed


data MeasurementBasis = HistoricalCost
    deriving stock (Data, Eq, Generic, Show)


data StandardRef = ConceptualFramework | IAS1 | IAS8 | IAS16 | IFRS15
    deriving stock (Data, Eq, Generic, Show)


data DepreciationMethod = StraightLine
    deriving stock (Data, Eq, Generic, Show)


data DepreciationStart = FromAvailableMonth
    deriving stock (Data, Eq, Generic, Show)


data DepreciationDefaults = DepreciationDefaults DepreciationMethod DepreciationStart Money
    deriving stock (Data, Eq, Generic, Show)


data EvidenceRule = EvidenceRule {
    requiresManualFactEvidence :: Bool
    , requiresOpeningEvidence :: Bool
    , requiresManualJournalEvidence :: Bool
    }
    deriving stock (Data, Eq, Generic, Show)


data PolicyTransition = Prospective | Retrospective
    deriving stock (Data, Eq, Generic, Show)


data PolicyContent = PolicyContent {
    policyTransition :: PolicyTransition
    , policyRounding :: RoundingMethod
    , capitalizationThreshold :: Money
    , measurementBasis :: MeasurementBasis
    , standardReferences :: Map Treatment [StandardRef]
    , depreciationDefaults :: DepreciationDefaults
    , supportedTreatments :: Set Treatment
    , evidenceRule :: EvidenceRule
    , policyRules :: Maybe [DecisionRule]
    -- ^ 利用者定義の判断規則（6.7.5）
    }
    deriving stock (Data, Eq, Generic, Show)


defaultPolicyContent :: PolicyContent
defaultPolicyContent =
    PolicyContent {
        policyTransition = Prospective
        , policyRounding = Down
        , capitalizationThreshold = functionalMoney 100_000
        , measurementBasis = HistoricalCost
        , standardReferences =
            Map.fromList
                [ (Expense, [ConceptualFramework])
                , (CapitalizePPE, [ConceptualFramework, IAS16])
                , (RecognizePayable, [ConceptualFramework])
                , (RecognizeReceivable, [ConceptualFramework])
                , (RecognizeRevenue, [ConceptualFramework, IFRS15])
                , (NoEntry, [ConceptualFramework])
                , (Depreciate, [IAS16, IAS8])
                , (Dispose, [IAS16])
                ]
        , depreciationDefaults = DepreciationDefaults StraightLine FromAvailableMonth (functionalMoney 0)
        , supportedTreatments =
            Set.fromList
                [ Expense
                , CapitalizePPE
                , RecognizePayable
                , RecognizeReceivable
                , RecognizeRevenue
                , SettleOpenItem
                , TransferFunds
                , OwnerEquity
                , Borrow
                , Repay
                , NoEntry
                , Depreciate
                , Dispose
                ]
        , evidenceRule = EvidenceRule True True True
        , policyRules = Nothing
        }


-- | 方針に含まれる判断規則（規則なしは空）。
policyDecisionRules :: PolicyContent -> [DecisionRule]
policyDecisionRules = fromMaybe [] . policyRules
