-- | プレゼンター：期首の取崩しの一覧と画面のタブ（@owl reversal@、設計書 6.24.4）。
module Interface.Presenter.Management.Reversal
    ( presentReversals
    , presentReversalPanel
    )
where

import Data.List (partition)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Text qualified as T

import Application.Port.Resolve.Reference (displayEntryIn)
import Domain.Book.State (BookState, bookLedger)
import Domain.Ledger.JournalEntry (EntryId, debitTotal, description, entryId)
import Domain.Shared.Reason (reasonToText)
import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Management.Reversal
import Interface.Presenter.Management.Recurring (OccurrencePanel (..))
import Interface.Presenter.Table (renderTable)
import Query.ReversalView


-- | 操作を待っているものを先に、続けて残りのすべて。
presentReversals :: Language -> BookState -> Day -> [ReversalPlanView] -> [Text]
presentReversals lang _ _ [] = [sayEmpty lang]
presentReversals lang state today views =
    [sayTitle lang (T.show today)]
        <> ( if null pending
                then [sayNothingPending lang]
                else
                    [sayPending lang (length pending)]
                        <> renderTable (header lang) (map (row lang state) pending)
                        <> [sayDraftHint lang | any ((== ReversalDue) . rpvStatus) pending]
                        <> [sayLeftoverHint lang | any hasLeftover pending]
           )
        <> ( if null others
                then []
                else
                    [T.empty, sayOthers lang]
                        <> renderTable
                            (header lang <> [sayColReason lang])
                            [row lang state v <> [reasonOf v] | v <- others]
           )
        <> [T.empty, sayNote lang]
    where
        (pending, others) = partition isUnsettled views
        hasLeftover v = case rpvStatus v of
            ReversalCalledOff _ (Just _) -> True
            _ -> False
        reasonOf v = case rpvStatus v of
            ReversalCalledOff (Just reason) _ -> reasonToText reason
            _ -> sayNoValue lang


presentReversalPanel :: Language -> BookState -> Day -> [ReversalPlanView] -> OccurrencePanel
presentReversalPanel lang state today views =
    OccurrencePanel {
        opContext = [sayTabContext lang (T.show today)]
        , opHeader = header lang
        , opRows = map (row lang state) views
        , opDetails = [[sayLeftoverHint lang | ReversalCalledOff _ (Just _) <- [rpvStatus v]] | v <- views]
        , opEmpty = sayEmpty lang
        , opNote = sayNote lang
        }


header :: Language -> [Text]
header lang =
    map
        ($ lang)
        [sayColOn, sayColEntry, sayColDescription, sayColAmount, sayColStatus, sayColReversing]


row :: Language -> BookState -> ReversalPlanView -> [Text]
row lang state v =
    [ T.show (rpvReverseOn v)
    , display (entryId (rpvEntry v))
    , description (rpvEntry v)
    , groupDigits (debitTotal (rpvEntry v))
    , status
    , maybe (sayNoValue lang) display reversing
    ]
    where
        display :: EntryId -> Text
        display = displayEntryIn (bookLedger state)
        (status, reversing) = case rpvStatus v of
            ReversalUpcoming -> (sayUpcoming lang, Nothing)
            ReversalDue -> (sayDue lang, Nothing)
            ReversalDrafted i -> (sayDrafted lang, Just i)
            ReversalPosted i -> (sayConfirmed lang, Just i)
            ReversalCalledOff _ leftover -> (sayWithdrawn lang, leftover)
