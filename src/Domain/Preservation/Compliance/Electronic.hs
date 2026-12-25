-- | 電子取引データの要件（設計書 6.20.4、FR-ETX-*）。
module Domain.Preservation.Compliance.Electronic
    ( electronic
    , tamperFinding
    , searchFindingsOf
    )
where

import Domain.LegalRule (LegalRule (..), LegalRuleRef, RuleSet, RuleValue (..), ruleRef)
import Domain.Preservation.Compliance.Assessment
import Domain.Preservation.Compliance.Finding
import Domain.Preservation.Compliance.Shared
import Domain.Preservation.Measure (PreservationRecord (..), isRecognizedTamperMeasure)
import Domain.Preservation.Practice
import Domain.Shared.Money (Money (..))
import Domain.Taxpayer (PeriodProfile (..))


-- | 電子取引データの要件（規則 4 条 1 項）：保存義務・原本・真実性・見読性などの前提・検索要件。
electronic :: Maybe RuleSet -> ComplianceInput -> ([LegalRuleRef], [Finding])
electronic set input =
    ( obligationRefs input <> baseRefs <> searchRefs
    , Satisfied ClassifiedRequirement
        : obligationFindings input
            <> [originalFinding input]
            <> [tamperFinding (ciRecords input) | not graced]
            <> baseFindings
            <> searchFindings
    )
    where
        (baseRefs, baseFindings) = case selectFor Nothing set input etxPreservationRule of
            Left problem -> ([], [Undetermined (RuleRequirement etxPreservationRule) problem])
            Right rule -> ([ruleRef rule], conditionsOf (const False) input rule)
        (searchRefs, searchFindings, graced) = searchFindingsOf set input


tamperFinding :: [PreservationRecord] -> Finding
tamperFinding records
    | any isRecognizedTamperMeasure measures = Satisfied TamperRequirement
    | null measures = Unsatisfied TamperRequirement NoTamperMeasure
    | otherwise = Undetermined TamperRequirement UnrecognizedTamperMeasure
    where
        measures = tamperMeasures records


-- | 検索要件。猶予措置を選んだときは、真実性の措置を求めない（第 3 の値が真）。
searchFindingsOf :: Maybe RuleSet -> ComplianceInput -> ([LegalRuleRef], [Finding], Bool)
searchFindingsOf set input = case declaredArrangement <$> ciDeclaration input of
    Nothing -> ([], [Undetermined SearchRequirement NoDeclaration], False)
    Just SearchFunction
        | hasSearchIndex input ->
            ([], [Satisfied SearchRequirement], False)
        | otherwise -> ([], [Unsatisfied SearchRequirement NoSearchCapability], False)
    Just SalesThresholdExemption -> case selectFor Nothing set input salesLimitRule of
        Left problem -> ([], [Undetermined SearchRequirement problem], False)
        Right rule -> ([ruleRef rule], salesFinding rule : conditionsOf (const False) input rule, False)
    Just OrganizedPaperOutput -> flagRule organizedOutputRule False
    Just GraceMeasure -> flagRule graceMeasureRule True
    Just (OtherException _) -> ([], [Undetermined SearchRequirement NotEvaluatedByOwl], False)
    where
        salesFinding rule = case (value rule, ciTaxProfile input >>= profileBaseSales) of
            (Threshold limit, Just base)
                | currency base /= currency limit ->
                    Undetermined SearchRequirement (UnexpectedRuleValue salesLimitRule)
                | minor base <= minor limit -> Satisfied SearchRequirement
                | otherwise -> Unsatisfied SearchRequirement (BaseSalesExceed base limit)
            (Threshold _, Nothing) -> Undetermined SearchRequirement BaseSalesUnknown
            _ -> Undetermined SearchRequirement (UnexpectedRuleValue salesLimitRule)
        flagRule i graced = case selectFor Nothing set input i of
            Left problem -> ([], [Undetermined SearchRequirement problem], False)
            Right rule -> case value rule of
                Flag True -> ([ruleRef rule], Satisfied SearchRequirement : conditionsOf (const False) input rule, graced)
                _ -> ([ruleRef rule], [Undetermined SearchRequirement (UnexpectedRuleValue i)], False)
