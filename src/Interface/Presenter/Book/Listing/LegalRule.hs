-- | 法令の規則と、判定の根拠
module Interface.Presenter.Book.Listing.LegalRule
    ( basisLines
    , presentRules
    , presentRule
    , ruleValueText
    )
where

import Data.Maybe (maybeToList)
import Data.Ratio (denominator, numerator)
import Data.Text (Text)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Book
import Domain.LegalRule
import Interface.Catalog.Cli.Listing
import Interface.Catalog.Language (Language)
import Interface.Presenter.Book.Listing.Common
import Interface.Presenter.LegalRule.Review (RuleBasisRow (..), presentRuleBasis)


-- | 判定に使った規則の版・出典・一次資料の確認（同じ規則は一度だけ）と、保証でない旨。
basisLines :: Language -> BookState -> [LegalRuleRef] -> [Text]
basisLines lang state refs = case Map.elems rules of
    [] -> []
    used -> concatMap basis used <> [say lang NotAuthority]
    where
        rules =
            Map.fromList
                [ ((i, version), rule)
                | LegalRuleRef i version _ <- refs
                , Just rule <- [findAdoptedRule i version (bookLegalRules state)]
                ]
        basis rule = let row = presentRuleBasis lang rule in [basisRule row, basisSource row, basisCheck row]


presentRules :: Language -> [LegalRule] -> [Text]
presentRules lang rules = case rules of
    [] -> [say lang NoRules]
    _ ->
        table
            lang
            [RuleColumn, EffectiveColumn, ValueColumn, CheckColumn]
            [ [ T.concat [ruleIdText (ruleId r), nameSeparator, T.show (ruleVersionNumber (ruleVersion r))]
              , effectiveText r
              , ruleValueText lang (value r)
              , basisCheck (presentRuleBasis lang r)
              ]
            | r <- rules
            ]
    where
        effectiveText r =
            joinedText
                [T.show (appliesFrom (effective r)), orNone lang T.show (appliesUntil (effective r))]


presentRule :: Language -> LegalRule -> [Text]
presentRule lang r =
    [basisRule basis, basisSource basis, url (source r), basisCheck basis]
        <> pairs
            lang
            ( [(NameColumn, n) | n <- maybeToList (ruleName r)]
                <> [ (FromColumn, T.show (appliesFrom (effective r)))
                   , (ToColumn, orNone lang T.show (appliesUntil (effective r)))
                   , (ValueColumn, ruleValueText lang (value r))
                   ]
                <> [(ConditionColumn, c) | Condition c <- preconditions r]
            )
    where
        basis = presentRuleBasis lang r


ruleValueText :: Language -> RuleValue -> Text
ruleValueText lang = \case
    RetentionPeriod _ years -> say lang (YearsValue years)
    Percentage rate ->
        let
            percent = rate * 100
        in
            say lang . PercentValue $
                if denominator percent == 1
                    then T.show (numerator percent)
                    else T.show (fromRational percent :: Double)
    AmountCap m -> yen m
    Threshold m -> yen m
    MinimumCount n -> T.show n
    Flag b -> yesNo lang b
    DeadlinePeriod _ -> say lang DeadlineRuleValue
    AllocationOrder _ -> say lang AllocationOrderValue
