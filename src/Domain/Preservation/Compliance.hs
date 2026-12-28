{- | 法定保存の評価（設計書 6.20.4, FR-PRS-005, FR-ETX-*）。純粋関数と、評価の記録（値オブジェクト）。

判断できない条件（規則の欠落・下書き・前提の欠落・未回答の申告・未確認や古い確認）があれば適合にしない（'NeedsReview'）。
保存先があること、ハッシュが一致すること、追記型の記録であることだけでは適合にしない（FR-PRS-005, FR-ETX-002）。
要件ごとの所見（'Finding'）を、満たした・満たさない・判断できないに分けて返す。
-}
module Domain.Preservation.Compliance
    ( ComplianceId
    , LocationFact (..)
    , Requirement (..)
    , Problem (..)
    , Finding (..)
    , ComplianceResult (..)
    , isUnresolvedResult
    , ComplianceInput (..)
    , assessCompliance
    , ComplianceAssessment (..)
    , ScannerDocumentClass (..)
    , scannerDocumentClass
    , PaperDisposalAssessment (..)
    , assessPaperDisposal
    )
where

import Domain.LegalRule (LegalRuleRef, RuleSet)
import Domain.Preservation.Classification (PreservationProfile (..))
import Domain.Preservation.Compliance.Assessment
import Domain.Preservation.Compliance.Disposal
import Domain.Preservation.Compliance.Electronic
import Domain.Preservation.Compliance.Finding
import Domain.Preservation.Compliance.Scanner
import Domain.Preservation.Compliance.Shared
import Domain.Taxpayer (isBusinessPeriod)


{- | 評価。結果・使った規則・要件ごとの所見を返す。

事業をしていない個人の課税期間は、保存区分によらず、事業の規則では判定しない（FR-TXP-006）。
規則の組がなければ規則に依存する要件はすべて要確認。電子取引以外の法定の保存区分は、OWL が要件を評価しないので要確認。
-}
assessCompliance
    :: Maybe RuleSet -> ComplianceInput -> (ComplianceResult, [LegalRuleRef], [Finding])
assessCompliance set input
    | any (not . isBusinessPeriod) (ciTaxProfile input) =
        (NotJudged, [], [Undetermined ClassifiedRequirement OutsideBusinessRules])
    | otherwise = (resultOf (ciClassification input) findings, refs, findings)
    where
        (refs, findings) = case ciClassification input of
            Nothing -> ([], [Undetermined ClassifiedRequirement Unclassified])
            Just PendingClassification -> ([], [Undetermined ClassifiedRequirement Unclassified])
            Just NonStatutoryReference -> nonStatutory input
            Just ElectronicTransactionPreservation -> electronic set input
            Just ScannerPreservation -> scanner set input
            Just other ->
                ( obligationRefs input
                , Satisfied ClassifiedRequirement
                    : obligationFindings input
                        <> [Undetermined (ProfileRequirement other) NotEvaluatedByOwl]
                )
