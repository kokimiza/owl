-- | 規則の TOML の表（設計書 6.19）。
module Infrastructure.RuleData.Table
    ( SetFile (..)
    , RuleFile (..)
    , ruleTable
    )
where

import Toml.Schema (FromValue (..), ParseTable, optKey, parseTableFromValue, reqKey, reqKeyOf)

import Domain.LegalRule
    ( Applicability (..)
    , Condition (..)
    , EvaluatorVersion (..)
    , LegalRule (..)
    , ReviewStatus (..)
    , RuleException (..)
    , RuleSetVersion
    , mkRuleId
    , mkRuleSetVersion
    , mkRuleVersion
    )
import Infrastructure.RuleData.Applicability
import Infrastructure.RuleData.Matcher
import Infrastructure.RuleData.Value


newtype SetFile = SetFile RuleSetVersion


instance FromValue SetFile where
    fromValue = parseTableFromValue (SetFile <$> reqKeyOf "version" (refine "rule set version" mkRuleSetVersion))


newtype RuleFile = RuleFile LegalRule


instance FromValue RuleFile where
    fromValue = parseTableFromValue (RuleFile <$> ruleTable)


ruleTable :: ParseTable l LegalRule
ruleTable =
    LegalRule
        <$> reqKeyOf "id" (refine "rule id" mkRuleId)
        <*> reqKeyOf "version" (refineInt "rule version" mkRuleVersion)
        <*> optKey "title"
        <*> (maybe (Applicability [] [] [] Nothing) unApplicability <$> optKey "applies-to")
        <*> (unEffective <$> reqKey "effective")
        <*> (maybe [] (map Condition) <$> optKey "preconditions")
        <*> (unValue <$> reqKey "value")
        <*> (maybe [] (map RuleException) <$> optKey "exceptions")
        <*> (EvaluatorVersion <$> reqKey "evaluator")
        <*> (unSource <$> reqKey "source")
        <*> reqKeyOf
            "review"
            (enum "review" [("draft", Draft), ("primary-source-checked", PrimarySourceChecked)])
