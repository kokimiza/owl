{- | 税務判定の照会（設計書 6.16.1、FR-TAX-002・004・014）。

判定ごとに、記録した Tx・置き換えの関係・要確認の理由を示す。過去の判定を現在の規則で評価し直さず、
記録したときの規則の版を使う。
-}
module Query.TaxAssessmentView
    ( TaxAssessmentView (..)
    , TaxReview (..)
    , TaxGap (..)
    , taxAssessmentViews
    )
where

import Data.List (sortOn)
import Data.Maybe (isNothing, maybeToList)

import Data.Map.Strict qualified as Map

import Domain.Book (BookState, TxHeader (..), bookLegalRules, bookTax)
import Domain.Event (DomainEvent (TaxEvent))
import Domain.LegalRule
import Domain.Shared.Money (minor)
import Domain.Shared.Reason (Reason)
import Domain.Tax
import Query.Traceability (TxRef (..))


-- | 要確認の理由。
data TaxReview
    = -- | 規則を選べない
      RuleNotChosen RuleGap
    | -- | 一次資料で確かめていない規則による
      DraftRuleUsed LegalRuleRef
    | -- | 前提を満たすと答えていない（答えていなければ 'Nothing'）
      ConditionOpen Condition (Maybe Bool)
    | -- | 仕入税額控除を判定できない
      CreditUndecided
    deriving stock (Eq, Show)


{- | 判定を支える根拠の不足。記録は受け付けるが、根拠のそろった判定と同じには見せない。
税額を伴わない区分では、税率と税額を求めない。
-}
data TaxGap
    = NoEvidenceAttached
    | NoRateStated
    | NoTaxableAmountStated
    | NoTaxAmountStated
    | -- | 税額が、課税標準の額 × 税率（丸める前の値）と 1 円以上違う
      TaxAmountDiffers Rational
    deriving stock (Eq, Show)


data TaxAssessmentView = TaxAssessmentView {
    viewAssessment :: TaxAssessment
    , viewRule :: Maybe LegalRule
    -- ^ 判定に使った版の規則（いま採用している版ではない）
    , viewReviews :: [TaxReview]
    , viewGaps :: [TaxGap]
    , viewReplaces :: Maybe (TaxAssessmentId, Reason)
    , viewRecordedIn :: Maybe TxRef
    }
    deriving stock (Eq, Show)


-- | すべての判定（課税期間・判定の識別子の順）。
taxAssessmentViews :: [(TxHeader, [DomainEvent])] -> BookState -> [TaxAssessmentView]
taxAssessmentViews history state =
    [ TaxAssessmentView {
        viewAssessment = a
        , viewRule = case taxAssessmentBasis a of
            RuleBasis (LegalRuleRef i version _) -> findAdoptedRule i version (bookLegalRules state)
            NoRuleBasis _ -> Nothing
        , viewReviews = reviewsOf a
        , viewGaps = gapsOf (taxAssessmentInput a)
        , viewReplaces = Map.lookup (taxAssessmentId a) replaced
        , viewRecordedIn = Map.lookup (taxAssessmentId a) recorded
        }
    | a <- sortOn (\a -> (taxPeriod (taxAssessmentInput a), taxAssessmentId a)) assessments
    ]
    where
        assessments = allTaxAssessments (bookTax state)
        replaced =
            Map.fromList
                [(new, (taxAssessmentId a, why)) | a <- assessments, Superseded new why <- [taxAssessmentStatus a]]
        recorded =
            Map.fromList
                [ (taxAssessmentId a, TxRef (txId header) (txRecordedAt header) (txActor header))
                | (header, events) <- history
                , TaxEvent event <- events
                , a <- maybeToList case event of
                    TaxAssessed new -> Just new
                    TaxReassessed new _ _ -> Just new
                    RegistrationChecked _ -> Nothing
                ]


gapsOf :: TaxAssessmentInput -> [TaxGap]
gapsOf input =
    [NoEvidenceAttached | null (taxEvidence input)]
        <> [NoRateStated | taxed, isNothing (taxRate input)]
        <> [NoTaxableAmountStated | isNothing (taxableAmount input)]
        <> [NoTaxAmountStated | taxed, isNothing (taxAmount input)]
        <> [ TaxAmountDiffers expected
           | Just rate <- [taxRate input]
           , Just amount <- [taxableAmount input]
           , Just tax <- [taxAmount input]
           , let
                expected = fromInteger (minor amount) * rate
           , abs (fromInteger (minor tax) - expected) >= 1
           ]
    where
        taxed = taxCategory input == Taxable


reviewsOf :: TaxAssessment -> [TaxReview]
reviewsOf a =
    ( case taxAssessmentBasis a of
        NoRuleBasis gap -> [RuleNotChosen gap]
        RuleBasis ref -> [DraftRuleUsed ref | isDraft ref]
    )
        <> [ ConditionOpen c (Map.lookup c =<< taxAnswers (taxAssessmentInput a))
           | c <- taxAssessmentOpenConditions a
           ]
        <> [ DraftRuleUsed ref
           | ref <- taxAssessmentDeductionRules a
           , isDraft ref
           , RuleBasis ref /= taxAssessmentBasis a
           ]
        <> [CreditUndecided | DeductionNeedsReview _ <- [taxAssessmentDeduction a]]
    where
        isDraft (LegalRuleRef _ _ checked) = checked /= PrimarySourceChecked
