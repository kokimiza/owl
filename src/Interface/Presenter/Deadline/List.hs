{- | プレゼンター：期限の一覧（設計書 6.27, FR-DLN-003）。

期限日・内容・区分・根拠（条項・規則の版・確認状態）・適用条件・金額・
完了状態を示す。休日の繰り延べで日が動いた場合は本来の日も示し、
祝日データの範囲外や下書き規則による判定は要確認として示す。
規則の組が未採用で税務の期限を出せない場合は、その旨と対処を示す。
-}
module Interface.Presenter.Deadline.List
    ( presentDeadlines
    , presentDeadlineRow
    , deadlineCategoryText
    , deadlineStateText
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Text qualified as T

import Application.Port.Resolve.Reference (displayDeadlineKey)
import Domain.Book.State (BookState)
import Domain.Deadline
    ( Deadline (..)
    , DeadlineCategory (..)
    )
import Domain.LegalRule (ReviewStatus (..), ruleSetVersionText)
import Domain.Shared.Money (minor)
import Interface.Catalog.Deadline.List
import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Language (Language)
import Query.DeadlineView (DeadlineView (..))


presentDeadlines :: Language -> Day -> Day -> Day -> BookState -> DeadlineView -> [Text]
presentDeadlines lang today from end state view =
    warnings <> listing
    where
        warnings =
            [missingRulesText lang (ruleSetVersionText version) | version <- viewMissingRuleSets view]
                <> [noTaxpayerText lang | not (viewHasTaxpayer view)]
        listing = case viewDeadlines view of
            [] -> [emptyText lang]
            deadlines ->
                headingText lang (T.show from) (T.show end) (length deadlines)
                    : concatMap (presentDeadlineRow lang today state) deadlines


presentDeadlineRow :: Language -> Day -> BookState -> Deadline -> [Text]
presentDeadlineRow lang today state deadline =
    [ lineText
        lang
        (T.show (deadlineDueOn deadline))
        (deadlineTitle deadline)
        (deadlineCategoryText lang (deadlineCategory deadline))
        (deadlineStateText lang today deadline)
        (displayDeadlineKey state (deadlineKey deadline))
    , detailText
        lang
        basis
        (maybe T.empty (noteText lang) (deadlineNote deadline))
        (maybe T.empty (amountText lang . groupDigits . minor) (deadlineAmount deadline))
        original
        uncertain
    ]
    where
        basis = case (deadlineBasis deadline, deadlineRuleVersion deadline, deadlineRuleReview deadline) of
            (Just provision, Just version, Just review) ->
                basisRuleText lang provision version (reviewText review)
            _ -> basisContractText lang
        reviewText = \case
            PrimarySourceChecked -> reviewCheckedText lang
            Draft -> reviewDraftText lang
        original
            | deadlineOriginalDueOn deadline /= deadlineDueOn deadline =
                originalText lang (T.show (deadlineOriginalDueOn deadline))
            | otherwise = T.empty
        uncertain
            | deadlineDeferralUncertain deadline = uncertainText lang
            | otherwise = T.empty


deadlineCategoryText :: Language -> DeadlineCategory -> Text
deadlineCategoryText lang = \case
    TaxFiling -> categoryTaxFilingText lang
    TaxPayment -> categoryTaxPaymentText lang
    Notification -> categoryNotificationText lang
    ContractNotice -> categoryContractNoticeText lang
    ContractPayment -> categoryContractPaymentText lang
    OtherDeadline -> categoryOtherText lang


deadlineStateText :: Language -> Day -> Deadline -> Text
deadlineStateText lang today deadline = case deadlineCompletedOn deadline of
    Just day -> stateCompletedText lang (T.show day)
    Nothing
        | deadlineDueOn deadline < today -> stateOverdueText lang
        | otherwise -> statePendingText lang
