{- | プレゼンター：期限の一覧（設計書 6.27, FR-DLN-003）。

期限日・内容・区分・根拠（条項・規則の版・確認状態）・適用条件・金額・
完了状態を示す。休日の繰り延べで日が動いた場合は本来の日も示し、
祝日データの範囲外や下書き規則による判定は要確認として示す。
規則の組が未採用で税務の期限を出せない場合は、その旨と対処を示す。
-}
module Interface.Presenter.Deadline.List
    ( presentDeadlines
    , PaymentCells (..)
    , paymentCells
    , deadlineCategoryText
    , deadlineStateText
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Text qualified as T

import Application.Port.Resolve.Reference (displayContractIn, displayDeadlineKey)
import Domain.Book.State (BookState, bookContracts)
import Domain.Contract (contractContent, contractId, contractTitle)
import Domain.Contract.Schedule
import Domain.Deadline
    ( Deadline (..)
    , DeadlineCategory (..)
    )
import Domain.LegalRule (ReviewStatus (..), ruleSetVersionText)
import Domain.Shared.Money (minor)
import Domain.Taxpayer (taxPeriodText)
import Interface.Catalog.Deadline.List
import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Language (Language)
import Interface.Presenter.Contract.Schedule (lineName, paymentStatusText)
import Query.DeadlineView (DeadlineView (..), DueItem (..))
import Query.ScheduleView (ScheduleView (..), paymentStatus)


presentDeadlines :: Language -> Day -> Day -> Day -> BookState -> DeadlineView -> [Text]
presentDeadlines lang today from end state view =
    warnings <> listing
    where
        warnings =
            [missingRulesText lang (ruleSetVersionText version) | version <- viewMissingRuleSets view]
                <> [noTaxpayerText lang | not (viewHasTaxpayer view)]
                <> [notInBusinessText lang (taxPeriodText period) | period <- viewUnjudgedPeriods view]
        listing = case viewDueItems view of
            [] -> [emptyText lang]
            deadlines ->
                headingText lang (T.show from) (T.show end) (length deadlines)
                    : foldMap itemLines deadlines
        itemLines = \case
            DueDeadline deadline -> presentDeadlineRow lang today state deadline
            DuePayment schedule line -> presentPaymentRow lang state schedule line


-- | 返済の一回：日付・契約・区分・状態と、その契約の短縮 ID。
presentPaymentRow :: Language -> BookState -> ScheduleView -> PlannedLine -> [Text]
presentPaymentRow lang state schedule line =
    [ lineText
        lang
        due
        title
        category
        status
        (displayContractIn (bookContracts state) (contractId (viewContract schedule)))
    , detailText lang basis T.empty (amountText lang amount) T.empty T.empty
    ]
    where
        PaymentCells due title category basis amount status = paymentCells lang schedule line


-- | 返済の一回の表示（一覧と画面で同じ）。
data PaymentCells = PaymentCells {
    paymentDue :: Text
    , paymentTitle :: Text
    , paymentCategory :: Text
    , paymentBasis :: Text
    , paymentShown :: Text
    , paymentState :: Text
    }


paymentCells :: Language -> ScheduleView -> PlannedLine -> PaymentCells
paymentCells lang schedule line =
    PaymentCells {
        paymentDue = T.show (dueOn line)
        , paymentTitle = contractTitle (contractContent (viewContract schedule))
        , paymentCategory = case side (viewTerms schedule) of
            Borrowed -> categoryRepaymentText lang
            Lent -> categoryCollectionText lang
        , paymentBasis = basisScheduleText lang (lineName lang (lineKey line))
        , paymentShown = groupDigits (minor (paymentOf line))
        , paymentState = paymentStatusText lang (paymentStatus schedule line)
        }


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
