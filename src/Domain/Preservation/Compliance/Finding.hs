-- | 法定保存の要件ごとの所見と、所見から決まる結果（設計書 6.20.4、FR-PRS-005）。
module Domain.Preservation.Compliance.Finding
    ( LocationFact (..)
    , Requirement (..)
    , Problem (..)
    , Finding (..)
    , ComplianceResult (..)
    , isUnresolvedResult
    , resultOf
    )
where

import Data.Data (Data)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)

import Domain.Evidence (SearchItem)
import Domain.LegalRule (Condition (..), RuleGap, RuleId)
import Domain.Preservation.Classification (PreservationProfile (..))
import Domain.Preservation.Retention (RetentionGap)
import Domain.Shared.Money (Money (..))
import Domain.Storage (Availability (..), LocationId)


-- | 所在の状態の事実（"Domain.Storage" から読む）。
data LocationFact = LocationFact {
    factLocation :: LocationId
    , factAvailability :: Availability
    , factObservedAt :: UTCTime
    , factVerifiedAt :: Maybe UTCTime
    -- ^ 内容のハッシュの一致を最後に確認した時刻
    }
    deriving stock (Data, Eq, Generic, Show)


data Requirement
    = ClassifiedRequirement
    | ObligationRequirement
    | RetentionRequirement
    | OriginalRequirement
    | TamperRequirement
    | SearchRequirement
    | -- | スキャナ保存の書類の区分（重要書類・一般書類）
      ScannerClassRequirement
    | ScannerResolutionRequirement
    | ScannerGradationRequirement
    | DeclaredCondition Condition
    | -- | 規則を選べない（規則の前提を評価できない）
      RuleRequirement RuleId
    | -- | OWL が要件を評価しない保存区分
      ProfileRequirement PreservationProfile
    deriving stock (Data, Eq, Generic, Show)


data Problem
    = Unclassified
    | NoObligation
    | -- | 法定保存の対象外に分類したが、期限を過ぎていない保存義務がある
      ObligationStillRunning
    | RetentionProblem [RetentionGap]
    | RuleProblem RuleGap
    | UnexpectedRuleValue RuleId
    | TaxPeriodUnknown
    | NoOriginalLocation
    | OriginalState Availability
    | OriginalNotVerified
    | VerificationStale UTCTime
    | NoTamperMeasure
    | UnrecognizedTamperMeasure
    | NoDeclaration
    | ConditionDenied
    | ConditionUnanswered
    | BaseSalesUnknown
    | BaseSalesExceed Money Money
    | -- | 確認済みの値がなく、その条件の検索で見つけられない項目
      SearchItemsUnconfirmed [SearchItem]
    | NotEvaluatedByOwl
    | -- | 事業をしていない個人の課税期間は、事業の規則では判定しない。ほかの義務があるかもしれない（FR-TXP-006）
      OutsideBusinessRules
    | -- | 重要書類か一般書類かを決められない
      DocumentClassUnknown
    | -- | スキャンの読み取りの事実が記録されていない
      ScanInfoMissing
    | -- | スキャンの読み取りの事実の項目が分からない
      ScanValueUnknown Text
    | -- | 実際の解像度（dpi）と、規則の下限
      ResolutionTooLow Int Int
    | -- | 実際の階調数と、規則の下限
      GradationTooLow Int Int
    | -- | 重要書類はカラー画像で読み取る
      ColorScanRequired
    deriving stock (Data, Eq, Generic, Show)


data Finding
    = Satisfied Requirement
    | Unsatisfied Requirement Problem
    | Undetermined Requirement Problem
    deriving stock (Data, Eq, Generic, Show)


data ComplianceResult
    = Compliant
    | PartiallyCompliant
    | NonCompliant
    | NotApplicable
    | NeedsReview
    | NotEvaluated
    | -- | 事業の規則では判定しない。義務の対象外とは違う（FR-TXP-006）
      NotJudged
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


-- | 利用者の対応か確認が残っている結果か。適合と、義務の対象外だけが残らない。
isUnresolvedResult :: ComplianceResult -> Bool
isUnresolvedResult = \case
    Compliant -> False
    NotApplicable -> False
    PartiallyCompliant -> True
    NonCompliant -> True
    NeedsReview -> True
    NotEvaluated -> True
    NotJudged -> True


-- | 所見から結果を決める（6.20.4 の表）。
resultOf :: Maybe PreservationProfile -> [Finding] -> ComplianceResult
resultOf profile findings
    | profile == Just NonStatutoryReference && not (any open findings) = NotApplicable
    | any brokenOriginal findings = NonCompliant
    | any undetermined findings = NeedsReview
    | not (any unsatisfied findings) = Compliant
    | any measureSatisfied findings = PartiallyCompliant
    | otherwise = NonCompliant
    where
        brokenOriginal = \case
            Unsatisfied OriginalRequirement (OriginalState _) -> True
            _ -> False
        open finding = undetermined finding || unsatisfied finding
        undetermined = \case Undetermined _ _ -> True; _ -> False
        unsatisfied = \case Unsatisfied _ _ -> True; _ -> False
        measureSatisfied = \case
            Satisfied r ->
                r
                    `elem` [ OriginalRequirement
                           , TamperRequirement
                           , SearchRequirement
                           , ScannerResolutionRequirement
                           , ScannerGradationRequirement
                           ]
            _ -> False
