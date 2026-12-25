{- | プレゼンター：税務判定の一覧と根拠（FR-TAX-002・004・008・014、設計書 6.16.1）。

判定には規則の版・出典・一次資料の確認日を必ず添える（設計書 11.5）。要確認なら理由をすべて示す。
-}
module Interface.Presenter.Tax.Assessment
    ( presentTaxAssessments
    , presentTaxAssessment
    , presentTaxOutcome
    )
where

import Data.Foldable (toList)
import Data.Text (Text)
import Data.Time.Clock (UTCTime (..))

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Application.Port.Resolve.Reference (displayEvidenceIn, displayTaxAssessmentIn)
import Domain.Book (BookState, bookEvidence, bookTax)
import Domain.LegalRule
import Domain.Shared.Id (displayId)
import Domain.Shared.Money (Money, minor)
import Domain.Shared.Reason (reasonToText)
import Domain.Tax
import Domain.Taxpayer (taxPeriodText)
import Interface.Catalog.Contract.Schedule (decimalText, percentText)
import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Tax.Assessment
import Interface.Presenter.Book.Listing (presentRule)
import Interface.Presenter.Table (renderTable)
import Interface.Presenter.Traceability.Explain (displayNode)
import Query.TaxAssessmentView
import Query.Traceability (NodeRef (EntityNode), TxRef (txRefId))


presentTaxAssessments :: Language -> BookState -> [TaxAssessmentView] -> [Text]
presentTaxAssessments lang state = \case
    [] -> [say NoAssessments]
    views ->
        renderTable
            (map say [IdColumn, PeriodLabel, SubjectLabel, CategoryLabel, TaxLabel, ResultLabel, StatusLabel])
            [ [ shownId state (taxAssessmentId a)
              , taxPeriodText (taxPeriod input)
              , displayNode state (EntityNode (taxSubject input))
              , say (categoryWord (taxCategory input))
              , maybe (say NoValue) yen (taxAmount input)
              , say (resultOf v)
              , say case taxAssessmentStatus a of
                    CurrentAssessment -> CurrentStatus
                    Superseded _ _ -> SupersededWord
              ]
            | v <- views
            , let
                a = viewAssessment v
                input = taxAssessmentInput a
            ]
            <> [say AuthorityNote]
    where
        say = taxText lang


-- | 一つの判定：対象と金額・結果と要確認の理由・規則・置き換えの関係。
presentTaxAssessment :: Language -> BookState -> TaxAssessmentView -> [Text]
presentTaxAssessment lang state v =
    [ line IdColumn (shownId state (taxAssessmentId a))
    , line SubjectLabel (displayNode state (EntityNode (taxSubject input)))
    , line PeriodLabel (taxPeriodText (taxPeriod input))
    , line CategoryLabel (say (categoryWord (taxCategory input)))
    , line RateLabel (orNone percentText (taxRate input))
    , line TaxableLabel (orNone yen (taxableAmount input))
    , line TaxLabel (orNone yen (taxAmount input))
    ]
        <> [line EvidenceLabel (displayEvidenceIn (bookEvidence state) e) | e <- taxEvidence input]
        <> [ line EvaluatedLabel (T.show (wholeSeconds (taxAssessmentEvaluatedAt a)))
           , line RecordedLabel (orNone (displayId . txRefId) (viewRecordedIn v))
           , line StatusLabel case taxAssessmentStatus a of
                CurrentAssessment -> say CurrentStatus
                Superseded new why -> say (SupersededStatus (shownId state new) (reasonToText why))
           ]
        <> [say (ReplacesLine (shownId state old) (reasonToText why)) | (old, why) <- toList (viewReplaces v)]
        <> resultLines lang v
        <> [say AnswersHeading | not (null met)]
        <> [T.unwords [say NoValue, c] | c <- met]
        <> [say RuleHeading]
        <> maybe [ruleIdText (taxRule input)] (presentRule lang) (viewRule v)
        <> [credit (taxAssessmentDeduction a), say AuthorityNote, say ScopeNote]
    where
        say = taxText lang
        line label value = say (LabelledLine (say label) value)
        orNone :: (a -> Text) -> Maybe a -> Text
        orNone = maybe (say NoValue)
        a = viewAssessment v
        input = taxAssessmentInput a
        met = [c | (Condition c, True) <- foldMap Map.toList (taxAnswers input)]
        credit =
            say . \case
                DeductionNotEvaluated -> CreditNotEvaluatedLine
                DeductionEligible amount -> CreditEligibleLine (yen amount)
                DeductionPartial rate amount -> CreditPartialLine (yen amount) (percentText rate)
                DeductionNotEligible -> CreditNotLine
                DeductionNeedsReview _ -> CreditReviewLine
                DeductionNotApplicable -> CreditNotApplicableLine


-- | 記録した直後に示す、結果と要確認の理由。判定は短縮 ID で指す。
presentTaxOutcome :: Language -> BookState -> Text -> [Text]
presentTaxOutcome lang state shown =
    concat
        [ resultLines lang v <> [taxText lang AuthorityNote]
        | v <- taxAssessmentViews [] state
        , shownId state (taxAssessmentId (viewAssessment v)) == shown
        ]


resultLines :: Language -> TaxAssessmentView -> [Text]
resultLines lang v =
    say (LabelledLine (say ResultLabel) (say (resultOf v)))
        : map (say . review) (viewReviews v) <> map (say . gap) (viewGaps v)
    where
        say = taxText lang
        review = \case
            RuleNotChosen (NoRuleFor rule day) -> NoRuleReview (T.show day) (ruleIdText rule)
            RuleNotChosen (AmbiguousRules rule versions) ->
                AmbiguousReview (ruleIdText rule) (T.unwords (map (T.show . ruleVersionNumber) versions))
            RuleNotChosen (DraftOnly ref) -> DraftRuleReview (refName ref)
            DraftRuleUsed ref -> DraftRuleReview (refName ref)
            ConditionOpen (Condition c) Nothing -> UnansweredReview c
            ConditionOpen (Condition c) (Just _) -> DeniedReview c
            CreditUndecided -> CreditReview
        gap = \case
            NoEvidenceAttached -> NoEvidenceGap
            NoRateStated -> NoRateGap
            NoTaxableAmountStated -> NoTaxableGap
            NoTaxAmountStated -> NoTaxGap
            TaxAmountDiffers expected ->
                DiffersGap
                    (foldMap yen (taxableAmount input))
                    (decimalText 2 expected)
                    (foldMap percentText (taxRate input))
                    (foldMap yen (taxAmount input))
        input = taxAssessmentInput (viewAssessment v)
        refName (LegalRuleRef rule _ _) = ruleIdText rule


resultOf :: TaxAssessmentView -> TaxText
resultOf v
    | needsReview (viewAssessment v) = NeedsReviewResult
    | null (viewGaps v) = SettledResult
    | otherwise = IncompleteResult


categoryWord :: TaxCategory -> TaxText
categoryWord = \case
    Taxable -> TaxableWord
    NonTaxable -> NonTaxableWord
    NotSubjectToTax -> NotSubjectWord
    ExportExempt -> ExportExemptWord


shownId :: BookState -> TaxAssessmentId -> Text
shownId = displayTaxAssessmentIn . bookTax


-- | 秒までの日時（記録には端数も残る）。
wholeSeconds :: UTCTime -> UTCTime
wholeSeconds t = t {utctDayTime = fromInteger (floor (utctDayTime t))}


yen :: Money -> Text
yen = groupDigits . minor
