{- | 法令の規則（設計書 6.19, FR-RUL-*）。

保存期間・免除の条件・計算方式の適用条件・経過措置の割合など、法令に基づく判定に使う値と条件を、
版を持つ不変のデータとして持つ。判定の関数は規則を引数で受け取り、規則の値をコードに書かない。
-}
module Domain.LegalRule
    ( module Domain.LegalRule.Ref
    , unknownConditions
    , TaxpayerType (..)
    , ConsumptionTaxStatus (..)
    , appliesToTaxpayer
    , Applicability (..)
    , anyone
    , Subject (..)
    , EffectivePeriod (..)
    , Condition (..)
    , RuleException (..)
    , EvaluatorVersion (..)
    , RuleValue (..)
    , DeadlineValue (..)
    , StartRule (..)
    , PeriodBasis (..)
    , Source (..)
    , LegalRule (..)
    , ruleRef
    , isEffectiveOn
    , RuleError (..)
    , validateRule
    , RuleSetVersion
    , mkRuleSetVersion
    , ruleSetVersionText
    , RuleSet
    , ruleSetVersion
    , ruleSetRules
    , mkRuleSet
    , RuleGap (..)
    , selectRule
    , latestAdoptedRule
    , checkedVersions
    , selectRuleOverlapping
    , LegalRuleState
    , emptyLegalRuleState
    , findRuleSet
    , adoptedRuleSets
    , findAdoptedRule
    , LegalRuleCommand (..)
    , LegalRuleEvent (..)
    , commandOf
    , AdoptionError (..)
    , decide
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Foldable (traverse_)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.LegalRule.Applicability
import Domain.LegalRule.Ref
import Domain.LegalRule.Rule
import Domain.LegalRule.RuleSet
import Domain.LegalRule.State
import Domain.LegalRule.Validation
import Domain.Shared.Validation


newtype LegalRuleCommand = AdoptRuleSet RuleSet
    deriving stock (Data, Eq, Generic, Show)


data AdoptionError
    = RuleSetAlreadyAdopted RuleSetVersion
    | -- | 採用済みの版と内容の違う同じ版（改正は新しい版にする。FR-RUL-004）
      RuleVersionChanged RuleId RuleVersion
    deriving stock (Data, Eq, Generic, Show)


-- | 記録されたイベントから、記録した操作を組み立て直す。
commandOf :: LegalRuleEvent -> LegalRuleCommand
commandOf (RuleSetAdopted set) = AdoptRuleSet set


decide :: LegalRuleCommand -> LegalRuleState -> Either [AdoptionError] [LegalRuleEvent]
decide (AdoptRuleSet set) state =
    fmap (: []) . toEither $
        RuleSetAdopted set
            <$ ( check
                    (Map.notMember (ruleSetVersion set) (adoptedSets state))
                    (RuleSetAlreadyAdopted (ruleSetVersion set))
                    *> traverse_ unchanged (ruleSetRules set)
               )
    where
        unchanged r = case findAdoptedRule (ruleId r) (ruleVersion r) state of
            Just earlier | earlier /= r -> failure [RuleVersionChanged (ruleId r) (ruleVersion r)]
            _ -> ok ()
