-- | 判断規則を事実に当てはめて提案を作る。確定はしない（設計書 6.7.5、P-16）。
module Domain.Policy.RuleService
    ( applyRules
    )
where

import Data.List (sort, sortOn)

import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Book.Account (Side (..))
import Domain.Fact (FactContent (..))
import Domain.Policy.Content
import Domain.Policy.Rule
import Domain.Policy.State
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Money


{- | 判断規則の適用（純粋・決定論的。規則の並び順によらない、P-16）。
同一性判定と消込には使わない。金額が正でない事実には提案を作らない。
-}
applyRules :: PolicyVersion -> RuleInput -> RuleApplication
applyRules version input
    | minor (amount fact) <= 0 = NoRuleMatched
    | otherwise = case sortOn (\r -> (drId r, drVersion r)) matched of
        [] -> NoRuleMatched
        [rule] -> SingleProposal (propose rule)
        many -> MultipleRulesMatched (sort (map drId many))
    where
        fact = riFact input
        matched =
            [ r
            | r <- policyDecisionRules (versionContent version)
            , roTreatment (drPropose r) `Set.member` supportedTreatments (versionContent version)
            , matches (drWhen r)
            ]
        matches c =
            maybe True (== kind fact) (rcFactKind c)
                && maybe True (\cp -> counterparty fact == Just cp) (rcCounterparty c)
                && maybe True (`T.isInfixOf` description fact) (rcDescriptionContains c)
                && maybe True (\m -> minor (amount fact) >= minor m) (rcMinAmount c)
                && maybe True (\m -> minor (amount fact) <= minor m) (rcMaxAmount c)
                && maybe True (\a -> riSourceAccount input == Just a) (rcSourceAccount c)
        propose rule =
            ProposedDecision {
                pdRuleId = drId rule
                , pdRuleVersion = drVersion rule
                , pdTreatment = roTreatment (drPropose rule)
                , pdLines = allocate (roLines (drPropose rule))
                , pdAutoConfirm = drAutoConfirm rule
                , pdActor = Rule (drId rule) (drVersion rule)
                }
        -- 割合で割り、端数は各側の最後の明細に寄せて借方・貸方を一致させる
        allocate templates =
            let
                total = minor (amount fact)
                withAmounts side =
                    let
                        lines' = [t | t <- templates, rltSide t == side]
                        floored = [floor (fromIntegral total * rltShare t) | t <- lines']
                        remainder = total - sum floored
                    in
                        [ (rltAccount t, rltSubaccount t, side, Money (currency (amount fact)) n)
                        | (t, n) <- zip lines' (adjustLast remainder floored)
                        ]
                adjustLast _ [] = []
                adjustLast r [x] = [x + r]
                adjustLast r (x : xs) = x : adjustLast r xs
            in
                withAmounts Debit <> withAmounts Credit
