-- | 契約の一覧と候補
module Interface.Presenter.Contract.Schedule.Listing
    ( presentScheduleList
    , presentCandidates
    )
where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Text qualified as T

import Application.Port.Resolve.Reference (displayContractIn)
import Domain.Book.State (BookState, bookContracts)
import Domain.Contract
import Domain.Contract.Schedule
import Domain.Shared.Money
import Interface.Catalog.Contract.Schedule
import Interface.Catalog.Journal.JournalList (groupDigits, moneyText)
import Interface.Catalog.Language (Language)
import Interface.Presenter.Contract.Schedule.Answer
import Interface.Presenter.Contract.Schedule.Words
import Interface.Presenter.Table (renderTable)
import Query.ScheduleView


-- | 契約ごとの、次の期日と残り。最後に、貸付と借入のそれぞれの合計を示す。
presentScheduleList :: Language -> BookState -> Day -> [ScheduleView] -> [Text]
presentScheduleList lang state day = \case
    [] -> [sayEmpty lang]
    views ->
        sayListHeading lang (T.show day)
            : renderTable
                ( map
                    ($ lang)
                    [ sayColContract
                    , sayColTitle
                    , sayColCounterparty
                    , sayColSide
                    , sayColNext
                    , sayColPayment
                    , sayColBalance
                    ]
                )
                (map row views)
                <> foldMap totals [Lent, Borrowed]
                <> [sayWarnOf lang (idOf view) warning | view <- views, warning <- warningTexts lang view]
                <> notes lang (foldMap (foldMap pure . nextLine) views)
        where
            totals one =
                [ sayTotalOf
                    lang
                    (moneyText lang (functionalMoney (minor within + minor beyond)))
                    (moneyText lang beyond)
                    (sideText lang one)
                    (moneyText lang within)
                | Just (within, beyond) <- [totalPrincipalDue one views]
                ]
    where
        idOf = displayContractIn (bookContracts state) . contractId . viewContract
        none = sayNoValue lang
        yen = maybe none (groupDigits . minor)
        row view =
            let
                next = nextLine view
            in
                [ idOf view
                , contractTitle (contractContent (viewContract view))
                , fromMaybe none (viewCounterpartyName view)
                , sideText lang (side (viewTerms view))
                , maybe none (dueText lang) next
                , yen (paymentOf <$> next)
                , yen (plannedBalance view)
                ]


-- | 語に合う契約が一つに決まらないときの候補。
presentCandidates :: Language -> BookState -> Text -> [ScheduleView] -> [Text]
presentCandidates lang state word = \case
    [] -> [sayNotFound lang word]
    views ->
        sayCandidates lang word
            : [ sayCandidate
                    lang
                    (fromMaybe (sayNoValue lang) (viewCounterpartyName view))
                    (displayContractIn (bookContracts state) (contractId (viewContract view)))
                    (contractTitle (contractContent (viewContract view)))
              | view <- views
              ]
