{-# LANGUAGE TemplateHaskell #-}

{- | 文言：税務判定（FR-TAX-001〜004・008・014、設計書 6.16.1）。
文言の正本は @messages/tax/assessment/@ の JSON 定義。
-}
module Interface.Catalog.Tax.Assessment
    ( TaxText (..)
    , taxText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/tax/assessment"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


-- | 引数は、メッセージのパラメータの名前の順。
data TaxText
    = NoAssessments
    | IdColumn
    | SubjectLabel
    | PeriodLabel
    | CategoryLabel
    | RateLabel
    | TaxableLabel
    | TaxLabel
    | EvidenceLabel
    | ResultLabel
    | StatusLabel
    | EvaluatedLabel
    | RecordedLabel
    | NoValue
    | LabelledLine Text Text
    | TaxableWord
    | NonTaxableWord
    | NotSubjectWord
    | ExportExemptWord
    | CurrentStatus
    | SupersededStatus Text Text
    | SupersededWord
    | ReplacesLine Text Text
    | SettledResult
    | NeedsReviewResult
    | NoRuleReview Text Text
    | AmbiguousReview Text Text
    | DraftRuleReview Text
    | UnansweredReview Text
    | DeniedReview Text
    | CreditReview
    | AnswersHeading
    | RuleHeading
    | CreditNotEvaluatedLine
    | CreditEligibleLine Text
    | CreditPartialLine Text Text
    | CreditNotLine
    | CreditReviewLine
    | CreditNotApplicableLine
    | AuthorityNote
    | ScopeNote
    | IncompleteResult
    | NoEvidenceGap
    | NoRateGap
    | NoTaxableGap
    | NoTaxGap
    | DiffersGap Text Text Text Text
    deriving stock (Eq, Show)


taxText :: Language -> TaxText -> Text
taxText lang = \case
    NoAssessments -> none locale
    IdColumn -> idColumn locale
    SubjectLabel -> subjectLabel locale
    PeriodLabel -> periodLabel locale
    CategoryLabel -> categoryLabel locale
    RateLabel -> rateLabel locale
    TaxableLabel -> taxableLabel locale
    TaxLabel -> taxLabel locale
    EvidenceLabel -> evidenceLabel locale
    ResultLabel -> resultLabel locale
    StatusLabel -> statusLabel locale
    EvaluatedLabel -> evaluatedLabel locale
    RecordedLabel -> recordedLabel locale
    NoValue -> noValue locale
    LabelledLine a b -> pair locale a b
    TaxableWord -> taxable locale
    NonTaxableWord -> nonTaxable locale
    NotSubjectWord -> notSubject locale
    ExportExemptWord -> exportExempt locale
    CurrentStatus -> current locale
    SupersededStatus a b -> superseded locale a b
    SupersededWord -> supersededWord locale
    ReplacesLine a b -> replaces locale a b
    SettledResult -> settled locale
    NeedsReviewResult -> needsReview locale
    NoRuleReview a b -> noRule locale a b
    AmbiguousReview a b -> ambiguous locale a b
    DraftRuleReview a -> draftRule locale a
    UnansweredReview a -> conditionUnanswered locale a
    DeniedReview a -> conditionDenied locale a
    CreditReview -> creditUndecided locale
    AnswersHeading -> answersHeading locale
    RuleHeading -> ruleHeading locale
    CreditNotEvaluatedLine -> creditNotEvaluated locale
    CreditEligibleLine a -> creditEligible locale a
    CreditPartialLine a b -> creditPartial locale a b
    CreditNotLine -> creditNot locale
    CreditReviewLine -> creditReview locale
    CreditNotApplicableLine -> creditNotApplicable locale
    AuthorityNote -> authorityNote locale
    ScopeNote -> scopeNote locale
    IncompleteResult -> incomplete locale
    NoEvidenceGap -> noEvidence locale
    NoRateGap -> noRate locale
    NoTaxableGap -> noTaxable locale
    NoTaxGap -> noTax locale
    DiffersGap a b c d -> differs locale a b c d
    where
        locale = localeOf lang
