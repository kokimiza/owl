{- | プレゼンター：定期取引（@owl recurring@、設計書 6.24.3・6.24.10）。

処理していない回を先に示す。回ごとに、仕訳・証憑の状態と、条件を記録した Tx を添える。
-}
module Interface.Presenter.Management.Recurring
    ( presentRecurringList
    , presentRecurring
    , OccurrencePanel (..)
    , presentOccurrencePanel
    )
where

import Data.Foldable (toList)
import Data.List (partition)
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day, addGregorianYearsClip)

import Data.Text qualified as T

import Application.Port.Resolve.Reference
    ( displayContractIn
    , displayEntryIn
    , displayEvidenceIn
    , displayJournalTemplateIn
    , displayRecurringIn
    )
import Domain.Book.Account (Side (..))
import Domain.Book.State
    ( BookState
    , bookContracts
    , bookEvidence
    , bookJournalTemplates
    , bookLedger
    , bookManagement
    )
import Domain.Contract (contractContent, contractId, findContract)
import Domain.Contract.Content (ContractInput (..))
import Domain.Evidence (SubjectEvidenceStatus (..))
import Domain.Management
import Domain.Management.Tags (Occurrence (..))
import Domain.Master.JournalTemplate (TemplateLine (..))
import Domain.Shared.Id (Id, Kind (..))
import Domain.Shared.IdResolution (displayIdAmong)
import Domain.Shared.Money (minor, toMoney)
import Domain.Shared.Reason (reasonToText)
import Interface.Catalog.Failure (FailureLabels (..))
import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Management.Recurring
import Interface.Presenter.Failure (labelsFor)
import Interface.Presenter.Table (renderTable)
import Query.RecurringView


-- | 画面のタブに並べる表（見出し・行・行ごとの詳細）。
data OccurrencePanel = OccurrencePanel {
    opContext :: [Text]
    , opHeader :: [Text]
    , opRows :: [[Text]]
    , opDetails :: [[Text]]
    , opEmpty :: Text
    , opNote :: Text
    }
    deriving stock (Eq, Show)


presentOccurrencePanel
    :: Language -> BookState -> Day -> [RecurringOccurrenceView] -> OccurrencePanel
presentOccurrencePanel lang state today views =
    OccurrencePanel {
        opContext = [showTabContext lang (T.show today)]
        , opHeader =
            map
                ($ lang)
                [showColDescription, showColDue, showColAmount, showColStatus, showColEntry, showColEvidence]
        , opRows =
            [ [ riDescription (contentOf v)
              , T.show (occurrenceDay (rovOccurrence v))
              , amountText lang v
              , statusText lang (rovStatus v)
              , entryText lang state v
              , evidenceText lang state v
              ]
            | v <- views
            ]
        , opDetails =
            [ showDetailSchedule lang (idOf state (rovRecurring v)) (scheduleText lang (riSchedule (contentOf v)))
                : [showDetailVaries lang | rovStatus v == Unprocessed, isNothing (rovAmount v)]
            | v <- views
            ]
        , opEmpty = showEmpty lang
        , opNote = showNote lang
        }
    where
        contentOf = recurringContent . rovRecurring


-- | 処理していない回と、登録している取引。
presentRecurringList :: Language -> BookState -> Day -> [RecurringOccurrenceView] -> [Text]
presentRecurringList lang state today views = case findAllRecurring (bookManagement state) of
    [] -> [showEmpty lang]
    registered ->
        showTitle lang (T.show today)
            : pendingLines
                <> [T.empty, showRegistered lang]
                <> renderTable
                    ( map
                        ($ lang)
                        [showColId, showColDescription, showColSchedule, showColAmount, showColNext, showColLast]
                    )
                    (map registeredRow registered)
    where
        pending = [v | v <- views, isPending v, occurrenceDay (rovOccurrence v) <= today]
        pendingLines = case pending of
            [] -> [showNothingPending lang]
            _ ->
                showPending lang (length pending)
                    : renderTable
                        ( map
                            ($ lang)
                            [showColDue, showColId, showColDescription, showColAmount, showColStatus, showColEntry]
                        )
                        [ [ T.show (occurrenceDay (rovOccurrence v))
                          , idOf state (rovRecurring v)
                          , riDescription (recurringContent (rovRecurring v))
                          , amountText lang v
                          , statusText lang (rovStatus v)
                          , entryText lang state v
                          ]
                        | v <- pending
                        ]
                        <> [showDraftHint lang | any ((== Unprocessed) . rovStatus) pending]
        registeredRow rec =
            let
                next = listToMaybe [v | v <- views, rovRecurring v == rec, occurrenceDay (rovOccurrence v) > today]
            in
                [ idOf state rec
                , riDescription (recurringContent rec)
                , scheduleText lang (riSchedule (recurringContent rec))
                , maybe (showNoValue lang) (amountText lang) next
                , maybe (showNoValue lang) (T.show . occurrenceDay . rovOccurrence) next
                , case recurringStatus rec of
                    RecurringInactive from _ -> T.show from
                    RecurringActive -> maybe (showNoValue lang) T.show (riEndsOn (recurringContent rec))
                ]


-- | 一つの定期取引：条件・金額の履歴・回ごとの仕訳と証憑。
presentRecurring
    :: Language
    -> BookState
    -> [Id 'KTx]
    -> Day
    -> RecurringRecords
    -> RecurringTransaction
    -> [RecurringOccurrenceView]
    -> [Text]
presentRecurring lang state known today records rec views =
    [ showHeading lang (riDescription content) (idOf state rec)
    , showSchedule
        lang
        (T.show (riStartsOn content))
        (scheduleText lang (riSchedule content))
        (maybe (showNoEnd lang) T.show (riEndsOn content))
    ]
        <> [ showForContract
                lang
                (contractTitle (contractContent contract))
                (displayContractIn (bookContracts state) (contractId contract))
           | Just i <- [riContract content]
           , Just contract <- [findContract i (bookContracts state)]
           ]
        <> [ showStopped lang (T.show from) (reasonToText reason) (txText (stoppedIn records))
           | RecurringInactive from reason <- [recurringStatus rec]
           ]
        <> [showRecorded lang (txText (registeredIn records)), T.empty]
        <> either
            (\i -> [showTemplate lang (displayJournalTemplateIn (bookJournalTemplates state) i)])
            (patternTable . toList)
            (riTemplate content)
        <> amountHistory
        <> [T.empty, showOccurrences lang]
        <> renderTable
            (map ($ lang) [showColDue, showColAmount, showColStatus, showColEntry, showColEvidence])
            [ [ T.show (occurrenceDay (rovOccurrence v))
              , amountText lang v
              , statusText lang (rovStatus v)
              , entryText lang state v
              , evidenceText lang state v
              ]
            | v <- shown <> next
            ]
        <> [showOlder lang (length older) | not (null older)]
        <> [showMore lang (length later) | not (null later)]
        <> [T.empty, showNote lang]
    where
        content = recurringContent rec
        labels = labelsFor state
        yen = groupDigits . minor . toMoney
        txText = maybe (showNoValue lang) (displayIdAmong known)
        -- 1 年より前の確定した回だけを省く。処理していない回は、いつのものでも示す
        (older, shown) = partition isOld (filter ((/= Upcoming) . rovStatus) views)
        (next, later) = splitAt 3 (filter ((== Upcoming) . rovStatus) views)
        isOld v = not (isPending v) && occurrenceDay (rovOccurrence v) < addGregorianYearsClip (-1) today
        patternTable lines' =
            renderTable
                (map ($ lang) [showColNumber, showColAccount, showColDebit, showColCredit])
                [ [ T.show n
                  , accountLabel labels (tlAccount line)
                  , if tlSide line == Debit then amount else T.empty
                  , if tlSide line == Credit then amount else T.empty
                  ]
                | (n, line) <- zip [1 :: Int ..] lines'
                , let
                    amount = maybe (showVaries lang) yen (tlAmount line)
                ]
        amountHistory
            | null (riAmounts content) = []
            | otherwise =
                [T.empty, showAmounts lang]
                    <> renderTable
                        (map ($ lang) [showColFrom, showColAmount, showColNumber, showColReason, showColRecorded])
                        [ [ T.show from
                          , maybe (showNoValue lang) groupDigits (plannedAmountOn (bookJournalTemplates state) rec from)
                          , T.unwords [lineAmountText n (minor (toMoney amount)) | (n, amount) <- amounts]
                          , maybe (showNoValue lang) (\(_, reason, _) -> reasonToText reason) change
                          , txText (maybe (registeredIn records) (\(_, _, tx) -> Just tx) change)
                          ]
                        | (from, amounts) <- riAmounts content
                        , let
                            change = listToMaybe (reverse [c | c@(day, _, _) <- repricedIn records, day == from])
                        ]


idOf :: BookState -> RecurringTransaction -> Text
idOf state = displayRecurringIn (bookManagement state) . recurringId


amountText :: Language -> RecurringOccurrenceView -> Text
amountText lang = maybe (showVaries lang) groupDigits . rovAmount


statusText :: Language -> OccurrenceStatus -> Text
statusText lang = \case
    Unprocessed -> showUnprocessed lang
    DraftedOccurrence _ -> showDrafted lang
    PostedOccurrence _ -> showConfirmed lang
    Upcoming -> showUpcoming lang


entryText :: Language -> BookState -> RecurringOccurrenceView -> Text
entryText lang state v = fromMaybe (showNoValue lang) case rovStatus v of
    DraftedOccurrence i -> Just (displayEntryIn (bookLedger state) i)
    PostedOccurrence i -> Just (displayEntryIn (bookLedger state) i)
    _ -> Nothing


scheduleText :: Language -> Schedule -> Text
scheduleText lang = \case
    Monthly EndOfMonth -> showMonthlyEnd lang
    Monthly (MonthDay n) -> showMonthlyOn lang n
    Yearly month EndOfMonth -> showYearlyEnd lang month
    Yearly month (MonthDay n) -> showYearlyOn lang n month


evidenceText :: Language -> BookState -> RecurringOccurrenceView -> Text
evidenceText lang state v = case rovEvidence v of
    Nothing -> showNoValue lang
    Just (Evidenced linked) -> T.unwords (map (displayEvidenceIn (bookEvidence state)) linked)
    Just (Waived _ reason) -> showEvidenceWaived lang (reasonToText reason)
    Just NoEvidence -> showEvidenceMissing lang
    Just EvidenceNotApplicable -> showNoValue lang
