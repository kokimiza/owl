-- | 帳簿が採用した規則の組の状態とイベント（設計書 6.19、FR-RUL-005）。
module Domain.LegalRule.State
    ( LegalRuleState (..)
    , emptyLegalRuleState
    , findRuleSet
    , adoptedRuleSets
    , findAdoptedRule
    , LegalRuleEvent (..)
    , applyEvent
    , latestAdoptedRule
    , checkedVersions
    )
where

import Data.Data (Data)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.LegalRule.Ref
import Domain.LegalRule.Rule
import Domain.LegalRule.RuleSet


-- | 帳簿が採用した規則の組（写し）。過去の判定は、その判定で使った版で再現する（FR-RUL-005）。
data LegalRuleState = LegalRuleState {
    adoptedSets :: !(Map.Map RuleSetVersion RuleSet)
    , adoptedRules :: !(Map.Map (RuleId, RuleVersion) LegalRule)
    -- ^ 採用した規則の版の索引（組をまたいで、同じ版は同じ内容）
    }
    deriving stock (Data, Eq, Generic, Show)


emptyLegalRuleState :: LegalRuleState
emptyLegalRuleState = LegalRuleState Map.empty Map.empty


findRuleSet :: RuleSetVersion -> LegalRuleState -> Maybe RuleSet
findRuleSet v = Map.lookup v . adoptedSets


adoptedRuleSets :: LegalRuleState -> [RuleSet]
adoptedRuleSets = Map.elems . adoptedSets


findAdoptedRule :: RuleId -> RuleVersion -> LegalRuleState -> Maybe LegalRule
findAdoptedRule i v = Map.lookup (i, v) . adoptedRules


newtype LegalRuleEvent = RuleSetAdopted RuleSet
    deriving stock (Data, Eq, Generic, Show)


applyEvent :: LegalRuleState -> LegalRuleEvent -> LegalRuleState
applyEvent state (RuleSetAdopted set) =
    LegalRuleState {
        adoptedSets = Map.insert (ruleSetVersion set) set (adoptedSets state)
        , adoptedRules =
            Map.union
                (adoptedRules state)
                (Map.fromList [((ruleId r, ruleVersion r), r) | r <- ruleSetRules set])
        }


{- | 採用した規則のうち、その日に効力のある確認済みの最新の版。

納税者の属性によらない規則（民法の充当の順序など）に使う。属性で決まる規則は 'selectRule' を使う。
-}
latestAdoptedRule :: RuleId -> Day -> LegalRuleState -> Maybe LegalRule
latestAdoptedRule i day state =
    snd
        <$> Map.lookupMax
            ( Map.filterWithKey
                (\(j, _) rule -> j == i && review rule /= Draft && isEffectiveOn day rule)
                (adoptedRules state)
            )


-- | 採用した規則のうち、一次資料で確認済みの版（適用期間は問わない。版の順）。
checkedVersions :: RuleId -> LegalRuleState -> [LegalRule]
checkedVersions i state =
    [rule | ((j, _), rule) <- Map.toAscList (adoptedRules state), j == i, review rule /= Draft]
