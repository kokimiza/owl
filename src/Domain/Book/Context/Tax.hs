-- | 納税者・税務・期限の判断に渡す、採用した規則と課税期間の属性（設計書 6.16・6.18・6.27）。
module Domain.Book.Context.Tax
    ( deadlineRuleSets
    , deadlineContext
    , taxpayerContext
    , taxContext
    )
where

import Data.Foldable (toList)
import Data.Maybe (listToMaybe)

import Domain.Book.State
import Domain.Shared.DateRange (rangeEnd, rangeStart)
import Domain.Shared.Ref (EntityRef (..))

import Domain.Contract qualified as Contract
import Domain.Deadline qualified as Deadline
import Domain.LegalRule qualified as LegalRule
import Domain.Period.FiscalYear qualified as Period
import Domain.Policy qualified as Policy
import Domain.Shared.Money qualified as Money
import Domain.Tax qualified as Tax
import Domain.Taxpayer qualified as Taxpayer


{- | 課税期間の属性ごとに、帳簿が採用した規則の組から期限の規則を供給する。
課税期間の末日に効力のある規則だけを使う。属性が指す組を帳簿が採用していなければ、
黙って別の版で代用せず、その版を 'Left' で返す。
-}
deadlineRuleSets
    :: BookState -> [Either LegalRule.RuleSetVersion (Taxpayer.PeriodProfile, [Deadline.DeadlineRule])]
deadlineRuleSets state =
    [ maybe
        (Left version)
        (Right . (profile,) . rulesFor profile)
        (LegalRule.findRuleSet version (bookLegalRules state))
    | profile <- maybe [] Taxpayer.currentProfiles (Taxpayer.findTaxpayer (bookTaxpayer state))
    , let
        version = Taxpayer.profileRules profile
    ]
    where
        rulesFor profile set =
            [ rule
            | legal <- LegalRule.ruleSetRules set
            , LegalRule.isEffectiveOn (rangeEnd (Taxpayer.profileRange profile)) legal
            , Just rule <- [Deadline.deadlineRuleFromLegalRule legal]
            ]


{- | 期限の判断に必要な事実：帳簿から導出できる期限か。
税務系は課税期間と規則の組から、契約系は契約と期限日から一意に決まるので、期間を区切って探さない。
-}
deadlineContext :: BookState -> Deadline.DeadlineContext
deadlineContext state = Deadline.DeadlineContext \case
    key@(Deadline.TaxDeadlineKey _ period) ->
        key
            `elem` [ Deadline.deadlineKey deadline
                   | Right (profile, rules) <- deadlineRuleSets state
                   , Taxpayer.profilePeriod profile == period
                   , deadline <- Deadline.taxDeadlines rules [profile]
                   ]
    key@(Deadline.ContractDeadlineKey contract _ due) ->
        key
            `elem` map
                Deadline.deadlineKey
                ( Deadline.deriveContractDeadlines
                    due
                    due
                    (toList (Contract.findContract contract (bookContracts state)))
                )


-- | 納税者の判断に必要な、会計年度・規則の組・証憑の事実。
taxpayerContext :: BookState -> Taxpayer.TaxpayerContext
taxpayerContext state =
    Taxpayer.TaxpayerContext
        (\i -> any ((== i) . Period.fiscalYearId) (Period.fiscalYears (bookYears state)))
        (`LegalRule.findRuleSet` bookLegalRules state)
        (flip entityExists state . RefEvidence)


-- | 税務の判断に必要な、対象・証憑・課税期間の属性・規則の組。
taxContext :: BookState -> Tax.TaxContext
taxContext state =
    Tax.TaxContext
        (flip entityExists state)
        (flip entityExists state . RefEvidence)
        (\p -> Taxpayer.findTaxpayer (bookTaxpayer state) >>= Taxpayer.findProfile p)
        (`LegalRule.findRuleSet` bookLegalRules state)
        (flip entityExists state . RefCounterparty)
        ( \p ->
            Taxpayer.selectedMethod . Taxpayer.methodSelection
                <$> (Taxpayer.findTaxpayer (bookTaxpayer state) >>= listToMaybe . Taxpayer.methodHistory p)
        )
        ( \p ->
            maybe
                Money.Down
                (Policy.policyRounding . Policy.versionContent)
                ( do
                    profile <- Taxpayer.findTaxpayer (bookTaxpayer state) >>= Taxpayer.findProfile p
                    Policy.applicablePolicy (rangeStart (Taxpayer.profileRange profile)) (bookPolicies state)
                )
        )
