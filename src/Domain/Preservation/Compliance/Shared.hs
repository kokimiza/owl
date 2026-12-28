-- | 保存区分に共通の要件：保存義務・保存期間・原本・規則の選択と前提への回答（設計書 6.20.4）。
module Domain.Preservation.Compliance.Shared
    ( activeResults
    , obligationRefs
    , obligationFindings
    , nonStatutory
    , selectFor
    , conditionsOf
    , originalFinding
    , tamperMeasures
    , searchFinding
    )
where

import Data.Maybe (mapMaybe)
import Data.Time.Clock (UTCTime (..), diffUTCTime)

import Data.Map.Strict qualified as Map

import Domain.Evidence (AcquisitionMethod (..))
import Domain.LegalRule
    ( Condition (..)
    , LegalRule (..)
    , LegalRuleRef
    , RuleId
    , RuleSet
    , Subject (..)
    , selectRule
    )
import Domain.Preservation.Compliance.Assessment
import Domain.Preservation.Compliance.Finding
import Domain.Preservation.Measure (MeasureKind (..), PreservationRecord (..), TamperMeasure (..))
import Domain.Preservation.Obligation
import Domain.Preservation.Practice
import Domain.Preservation.Retention (isExpired, retentionGaps, retentionRefs, retentionStatus)
import Domain.Storage (Availability (..))
import Domain.Taxpayer (PeriodProfile (..))


activeResults :: ComplianceInput -> [RetentionRecord]
activeResults input = [latestRetention o | o <- ciObligations input, isActiveObligation o]


obligationRefs :: ComplianceInput -> [LegalRuleRef]
obligationRefs = concatMap (retentionRefs . recordedResult) . activeResults


obligationFindings :: ComplianceInput -> [Finding]
obligationFindings input = case activeResults input of
    [] -> [Unsatisfied ObligationRequirement NoObligation]
    results ->
        Satisfied ObligationRequirement
            : case concatMap (retentionGaps . recordedResult) results of
                [] -> [Satisfied RetentionRequirement]
                gaps -> [Undetermined RetentionRequirement (RetentionProblem gaps)]


-- | 法定保存の対象外。期限を過ぎていない保存義務が残っていれば、分類と義務が食い違うので、対象外とせず要確認とする。
nonStatutory :: ComplianceInput -> ([LegalRuleRef], [Finding])
nonStatutory input
    | all (isExpired . retentionStatus today . recordedResult) (activeResults input) =
        ([], [Satisfied ClassifiedRequirement])
    | otherwise = (obligationRefs input, [Undetermined ClassifiedRequirement ObligationStillRunning])
    where
        today = utctDay (ciNow input)


-- | 取引の日の規則。取得経路で対象を限る規則には、経路を渡す。
selectFor
    :: Maybe AcquisitionMethod -> Maybe RuleSet -> ComplianceInput -> RuleId -> Either Problem LegalRule
selectFor method set input i = case set of
    Nothing -> Left TaxPeriodUnknown
    Just s -> either (Left . RuleProblem) Right (selectRule s i subject (ciTransactionDay input))
    where
        subject =
            Subject
                (profileTaxpayerType <$> ciTaxProfile input)
                Nothing
                method
                (profileConsumptionTax <$> ciTaxProfile input)


-- | 規則の前提への回答。答えがなく、記録の裏付けもない前提は判断できない。
conditionsOf :: (Condition -> Bool) -> ComplianceInput -> LegalRule -> [Finding]
conditionsOf backed input rule = map answer (preconditions rule)
    where
        answers = maybe Map.empty declaredAnswers (ciDeclaration input)
        answer c = case Map.lookup c answers of
            Just True -> Satisfied (DeclaredCondition c)
            Just False -> Unsatisfied (DeclaredCondition c) ConditionDenied
            Nothing
                | backed c -> Satisfied (DeclaredCondition c)
                | otherwise -> Undetermined (DeclaredCondition c) ConditionUnanswered


-- | 原本：確認済み（又は接続中）で、内容のハッシュの確認が新しい所在が一つでもあること。過去の確認を現在の状態としない。
originalFinding :: ComplianceInput -> Finding
originalFinding input = case ciLocations input of
    [] -> Unsatisfied OriginalRequirement NoOriginalLocation
    facts
        | any (\f -> usable f && fresh f) facts -> Satisfied OriginalRequirement
        | a : _ <- [factAvailability f | f <- facts, factAvailability f `elem` [Missing, Corrupted]] ->
            Unsatisfied OriginalRequirement (OriginalState a)
        | t : _ <- latestFirst (mapMaybe factVerifiedAt facts) ->
            Undetermined OriginalRequirement (VerificationStale t)
        | otherwise -> Undetermined OriginalRequirement OriginalNotVerified
    where
        usable f = factAvailability f `elem` [Verified, Online]
        fresh f = case factVerifiedAt f of
            Just t -> t <= ciNow input && diffUTCTime (ciNow input) t <= ciFreshness input
            Nothing -> False
        latestFirst ts = [maximum ts | not (null ts)]


-- | 記録した改ざん防止の措置。
tamperMeasures :: [PreservationRecord] -> [TamperMeasure]
tamperMeasures records = [m | r <- records, TamperPrevention m <- [recordMeasure r]]


{- | 検索機能による検索要件。検索（"Query.EvidenceSearch"）は帳簿の証憑をすべて調べるので、準備の記録は求めない。
検索できるのは確認済みの値だけなので、取引年月日・金額・取引先のどれかが未確認なら、満たしたと決めない。
-}
searchFinding :: ComplianceInput -> Finding
searchFinding input = case ciUnsearchable input of
    [] -> Satisfied SearchRequirement
    items -> Undetermined SearchRequirement (SearchItemsUnconfirmed items)
