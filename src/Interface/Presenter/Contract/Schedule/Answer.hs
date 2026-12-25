-- | 次の期日・残り・過ぎた回・注意（UX-006）
module Interface.Presenter.Contract.Schedule.Answer
    ( headingLines
    , scheduleTitle
    , answerLines
    , answerTexts
    , nextText
    , endingText
    , balanceText
    , warningTexts
    , pastText
    , positionText
    )
where

import Data.Maybe (fromMaybe)
import Data.Text (Text)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Application.Port.Resolve.Reference (displayContractIn)
import Domain.Book.State (BookState, bookContracts)
import Domain.Contract
import Domain.Contract.Schedule
import Domain.Shared.Money
import Interface.Catalog.Contract.Schedule
import Interface.Catalog.Journal.JournalList (moneyText)
import Interface.Catalog.Language (Language)
import Interface.Presenter.Contract.Schedule.Words
import Interface.Presenter.History.Log (joinTexts)
import Query.ScheduleView


headingLines :: Language -> BookState -> ScheduleView -> [Text]
headingLines lang state view =
    [ scheduleTitle lang state view
    , sayCounterparty lang (fromMaybe (sayNoValue lang) (viewCounterpartyName view))
    , case opening (viewTerms view) of
        AtInception day amount -> sayInception lang (money amount) (T.show day) sided
        CarriedIn day amount -> sayCarriedIn lang (money amount) (T.show day) sided
    ]
    where
        money = moneyText lang . toMoney
        sided = sideText lang (side (viewTerms view))


scheduleTitle :: Language -> BookState -> ScheduleView -> Text
scheduleTitle lang state view =
    sayTitle
        lang
        (displayContractIn (bookContracts state) (contractId (viewContract view)))
        (contractTitle (contractContent (viewContract view)))


answerLines :: Language -> ScheduleView -> [Text]
answerLines lang view = answerTexts lang view <> pastText lang view <> positionText lang view <> warningTexts lang view


-- | 次はいつ・いくらか、いつ終わるか、残りはいくらか。
answerTexts :: Language -> ScheduleView -> [Text]
answerTexts lang view = nextText lang view <> endingText lang view <> balanceText lang view


-- | 次の期日と金額。
nextText :: Language -> ScheduleView -> [Text]
nextText lang view = case viewLines view of
    Left _ -> [sayBrokenTerms lang]
    Right _ -> [maybe (sayFinished lang) next (nextLine view)]
    where
        money = moneyText lang
        next l =
            (case side (viewTerms view) of Lent -> sayNextReceived; Borrowed -> sayNextPaid)
                lang
                (money (paymentOf l))
                (marked lang l (dayText lang (dueOn l)))
                (money (interestAmount l))
                (money (principal l))


-- | 最後の期日と、そこまでの回数。
endingText :: Language -> ScheduleView -> [Text]
endingText lang view = case reverse (snd (comingLines view)) of
    final : before -> [sayEndsOn lang (length before + 1) (T.show (dueOn final))]
    [] -> []


-- | 基準の日の残りと、1 年以内・1 年超の内訳。
balanceText :: Language -> ScheduleView -> [Text]
balanceText lang view = foldMap said ((,) <$> plannedBalance view <*> principalDue view)
    where
        money = moneyText lang
        said (balance, (within, beyond)) =
            [sayBalanceNow lang (money balance) (money beyond) (T.show (viewReference view)) (money within)]


-- | 予定の注意の文。登録・変更の結果にも同じ文を示す。
warningTexts :: Language -> ScheduleView -> [Text]
warningTexts lang = map text . scheduleWarnings
    where
        text = \case
            FinalPaymentLarger final before ->
                sayWarnFinal lang (moneyText lang (paymentOf final)) (moneyText lang (paymentOf before))
            EndsEarlier planned agreed -> sayWarnEarly lang agreed planned
            MatchesLeftBehind count -> sayWarnLeftBehind lang count
            PaymentsDiffer count -> sayWarnDiffer lang count
            NewScheduleNeeded n -> sayWarnNewSchedule lang n


-- | 期日を過ぎた回のうち、支払いを仕訳で確かめられたもの。
pastText :: Language -> ScheduleView -> [Text]
pastText lang view = foldMap said (pastPayments view)
    where
        said past =
            [ sayPastSummary
                lang
                (moneyText lang (pastOutstanding past))
                (sum (pastCounts past))
                ( joinTexts
                    lang
                    [sayStatusCount lang n (paymentStatusText lang one) | (one, n) <- Map.toList (pastCounts past)]
                )
            ]


-- | 基準の日の終わりの、利息の見越し・繰延べ。
positionText :: Language -> ScheduleView -> [Text]
positionText lang view =
    [ (case positionKind position of Accrued -> sayAccruedNow; Unexpired _ -> sayUnexpiredNow)
        lang
        (moneyText lang (positionAmount position))
        (T.show (viewReference view))
    | position <- foldMap pure (viewPosition view)
    , minor (positionAmount position) > 0
    ]
