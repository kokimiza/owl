-- | 納税者・税務・期限の判断に渡す、採用した規則と課税期間の属性（設計書 6.16・6.18・6.27）。
module Domain.Book.Context.Tax
    ( deadlineRuleSets
    , deadlineContext
    , receivedDeadlineContext
    , taxpayerContext
    , taxReturnContext
    , taxContext
    , KnownPremises (..)
    , taxContextsOf
    )
where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust, listToMaybe)

import Domain.Book.State
import Domain.Shared.DateRange (rangeEnd, rangeStart)
import Domain.Shared.Ref (EntityRef (..))

import Domain.Contract qualified as Contract
import Domain.Deadline qualified as Deadline
import Domain.LegalRule qualified as LegalRule
import Domain.Period.FiscalYear qualified as Period
import Domain.Policy qualified as Policy
import Domain.Reporting qualified as Report
import Domain.Shared.Money qualified as Money
import Domain.Tax qualified as Tax
import Domain.TaxReturn qualified as TaxReturn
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
        (Right . (profile,) . deadlineRulesFor profile)
        (LegalRule.findRuleSet version (bookLegalRules state))
    | profile <- maybe [] Taxpayer.currentProfiles (Taxpayer.findTaxpayer (bookTaxpayer state))
    , let
        version = Taxpayer.profileRules profile
    ]


-- | 課税期間の末日に効力のある、期限の規則。
deadlineRulesFor :: Taxpayer.PeriodProfile -> LegalRule.RuleSet -> [Deadline.DeadlineRule]
deadlineRulesFor profile set =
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


{- | 届いた期限の完了を確かめる事実。@knew@ は、期限のもとになった属性や契約の今の値を、書いた人が知っていたか。

知らなければ、税務の期限は、その課税期間の属性として記録されたもののどれかから導ければよく、契約の期限は、契約があればよい。
-}
receivedDeadlineContext :: (Deadline.DeadlineKey -> Bool) -> BookState -> Deadline.DeadlineContext
receivedDeadlineContext knew state = Deadline.DeadlineContext \case
    key | knew key -> Deadline.isDerivableDeadline (deadlineContext state) key
    key@(Deadline.TaxDeadlineKey _ period) ->
        any
            (\profile -> key `elem` map Deadline.deadlineKey (Deadline.taxDeadlines (rulesOf profile) [profile]))
            (profilesOf period state)
    Deadline.ContractDeadlineKey contract _ _ -> isJust (Contract.findContract contract (bookContracts state))
    where
        rulesOf profile =
            maybe
                []
                (deadlineRulesFor profile)
                (LegalRule.findRuleSet (Taxpayer.profileRules profile) (bookLegalRules state))


-- | 課税期間の属性として記録されたもの（新しい順）。
profilesOf :: Taxpayer.TaxPeriodId -> BookState -> [Taxpayer.PeriodProfile]
profilesOf period state =
    map
        Taxpayer.recordedProfile
        (foldMap (Taxpayer.profileHistory period) (Taxpayer.findTaxpayer (bookTaxpayer state)))


-- | 納税者の判断に必要な、会計年度・規則の組・証憑の事実。
taxpayerContext :: BookState -> Taxpayer.TaxpayerContext
taxpayerContext state =
    Taxpayer.TaxpayerContext
        (\i -> any ((== i) . Period.fiscalYearId) (Period.fiscalYears (bookYears state)))
        (`LegalRule.findRuleSet` bookLegalRules state)
        (flip entityExists state . RefEvidence)


-- | 申告の記録の判断に必要な、課税期間と確定した報告の事実。
taxReturnContext :: BookState -> TaxReturn.TaxReturnContext
taxReturnContext state =
    TaxReturn.TaxReturnContext
        (\period -> not (null (profilesOf period state)))
        (\report -> isJust (Report.findReport report (bookReports state)))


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
                (roundingUnder state)
                (Taxpayer.findTaxpayer (bookTaxpayer state) >>= Taxpayer.findProfile p)
        )


-- | 課税期間の初日に効力のある方針の、端数処理。
roundingUnder :: BookState -> Taxpayer.PeriodProfile -> Money.RoundingMethod
roundingUnder state profile =
    maybe
        Money.Down
        (Policy.policyRounding . Policy.versionContent)
        (Policy.applicablePolicy (rangeStart (Taxpayer.profileRange profile)) (bookPolicies state))


-- | 税務の判定の前提のうち、書いた人が今の値を知っていたもの。
data KnownPremises = KnownPremises {
    knewProfile :: Bool
    , knewMethod :: Bool
    , knewPolicy :: Bool
    }


{- | その課税期間の判定を、書いた人が見ていたかもしれない前提の組（今の前提が先頭）。

知っていた前提は今の値だけとし、知らないものは、属性・計算方式の履歴と、方針の版ごとの端数処理を組み合わせる。
-}
taxContextsOf :: KnownPremises -> Taxpayer.TaxPeriodId -> BookState -> NonEmpty Tax.TaxContext
taxContextsOf known period state =
    now
        :| [ now {
                Tax.profileOf = \p -> if p == period then Just profile else Tax.profileOf now p
                , Tax.methodOf = \p -> if p == period then method else Tax.methodOf now p
                , Tax.roundingFor = const rounding
                }
           | profile <- if knewProfile known then toList (Tax.profileOf now period) else profilesOf period state
           , method <- if knewMethod known then [Tax.methodOf now period] else Nothing : map Just methods
           , rounding <- if knewPolicy known then [roundingUnder state profile] else roundings
           ]
    where
        now = taxContext state
        methods =
            map
                (Taxpayer.selectedMethod . Taxpayer.methodSelection)
                (foldMap (Taxpayer.methodHistory period) (Taxpayer.findTaxpayer (bookTaxpayer state)))
        used =
            map (Policy.policyRounding . Policy.versionContent) (Policy.allPolicyVersions (bookPolicies state))
        roundings = [r | r <- [minBound ..], r == Money.Down || r `elem` used]
