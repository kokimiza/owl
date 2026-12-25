{- | プレゼンター：返済の予定の画面（設計書 6.34.7・11.7、FR-SCH-009）。

先頭に答え（次はいつ・いくら、残り、注意）を置き、行には金額だけを並べ、選んだ行の理由を下に示す。
回が多ければ年ごとにまとめる。変更は、効き始める所に行として挟む。
-}
module Interface.Presenter.Contract.Timeline
    ( TimelineScreen (..)
    , TimelineRow (..)
    , Fold (..)
    , presentTimeline
    , timelineRows
    , foldsAround
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Calendar (toGregorian)

import Data.List.NonEmpty qualified as NE
import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Book (BookState)
import Domain.Contract
import Domain.Contract.Schedule
import Domain.Contract.Settlement (settledBy)
import Domain.Ledger.JournalEntry (EntryId)
import Domain.Shared.Id (Id, Kind (KTx))
import Domain.Shared.Money (Money (..), currency, minor)
import Domain.Shared.Reason (reasonToText)
import Interface.Catalog.Contract.Schedule
import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Retro (cursorBlank)
import Interface.Presenter.Contract.Schedule
import Query.ScheduleView


-- | 行のまとまり。開くと、一つずつの回を示す。
data Fold = EarlierPayments | PaymentsIn Integer
    deriving stock (Eq, Ord, Show)


-- | @tlCells@ は、列に分けない文か、列ごとの文字。
data TimelineRow = TimelineRow {
    tlCells :: Either Text [Text]
    , tlFold :: Maybe Fold
    , tlIsNext :: Bool
    , tlDetail :: [Text]
    , tlRecordedIn :: Maybe (Id 'KTx)
    -- ^ この行のもとになった記録（利率を決めた変更か、契約したときの条件）
    , tlEntry :: Maybe EntryId
    -- ^ この回に対応付けた仕訳（いくつかあれば、最後に対応付けたもの）
    }
    deriving stock (Eq, Show)


data TimelineScreen = TimelineScreen {
    tlTitle :: Text
    , tlAnswers :: [Text]
    , tlWarnings :: [Text]
    , tlProgress :: Maybe (Text, Rational, Text)
    -- ^ 返し終えた割合：名前・割合・数値
    , tlNote :: Text
    , tlHeader :: [Text]
    , tlRows :: [TimelineRow]
    }
    deriving stock (Eq, Show)


presentTimeline :: Language -> BookState -> [Id 'KTx] -> ScheduleView -> Set Fold -> TimelineScreen
presentTimeline lang state known view opened =
    TimelineScreen {
        tlTitle = scheduleTitle lang state view
        , tlAnswers = nextText lang view <> balanceText lang view <> pastText lang view
        , tlWarnings = warningTexts lang view
        , tlProgress = progress <$> plannedBalance view
        , tlNote = sayTimelineNote lang
        , tlHeader =
            map
                ($ lang)
                [const T.empty, sayColDue, sayColPayment, sayColPrincipal, sayColInterest, sayColBalance]
        , tlRows = timelineRows lang state known view opened
        }
    where
        lentAmount = minor (openingAmount (opening (viewTerms view)))
        progress balance =
            let
                ratio = fromInteger (lentAmount - minor balance) / fromInteger lentAmount :: Rational
            in
                ( sayProgressLabel lang
                , ratio
                , T.intercalate
                    cursorBlank
                    (sayProgressValue lang (T.show (floor (ratio * 100) :: Integer)) : endingText lang view)
                )


timelineRows :: Language -> BookState -> [Id 'KTx] -> ScheduleView -> Set Fold -> [TimelineRow]
timelineRows lang state known view opened =
    foldMap
        (\ls -> folded EarlierPayments (sayEarlierRow lang (length ls)) (earlierDetail ls) ls)
        (NE.nonEmpty earlier)
        <> if length coming > unfoldedLimit
            then foldMap yearRows (NE.groupWith yearOf coming)
            else payments coming
    where
        (earlier, coming) = comingLines view
        next = nextLine view
        -- まとめずに並べる回の数（月ごとの返済で 2 年分）
        unfoldedLimit = 24 :: Int
        yearOf l = case toGregorian (dueOn l) of (year, _, _) -> year
        yearRows ls@(l :| _) =
            folded (PaymentsIn (yearOf l)) (sayYearRow lang (length ls) (T.show (yearOf l))) (yearDetail ls) ls
        folded one label detail ls =
            let
                isOpen = one `Set.member` opened
                money of' = groupDigits (sum (fmap (minor . of') ls))
            in
                TimelineRow {
                    tlCells =
                        Right
                            [ if isOpen then sayMarkOpen lang else sayMarkClosed lang
                            , label
                            , money paymentOf
                            , money principal
                            , money interestAmount
                            , yen (remaining (NE.last ls))
                            ]
                    , tlFold = Just one
                    , tlIsNext = False
                    , tlDetail = label : detail <> [sayFoldHint lang]
                    , tlRecordedIn = viewAgreedIn view
                    , tlEntry = Nothing
                    }
                    : if isOpen then payments (NE.toList ls) else []
        payments = foldMap (\l -> map changeRow (changesBefore l) <> [paymentRow l])
        paymentRow l =
            let
                explanation = explainPayment view l
            in
                TimelineRow {
                    tlCells =
                        Right
                            [ markOf l
                            , marked lang l (dayText lang (dueOn l))
                            , yen (paymentOf l)
                            , yen (principal l)
                            , yen (interestAmount l)
                            , yen (remaining l)
                            ]
                    , tlFold = Nothing
                    , tlIsNext = Just (lineKey l) == fmap lineKey next
                    , tlDetail = paymentLines lang state known view l
                    , tlRecordedIn = maybe (viewAgreedIn view) viewAmendedIn (explainedRateChange explanation)
                    , tlEntry =
                        settledBy . matchedSettlement
                            <$> lastOf' [m | m <- matchesOf view (lineKey l), isJust (matchedOn m)]
                    }
        -- 支払いの記録がある回は、その状態を。なければ、次の期日の印を示す
        markOf l = case paymentStatus view l of
            NeedsReview -> sayMarkReview lang
            Paid -> sayMarkPaid lang
            PartlyPaid -> sayMarkPartly lang
            AwaitsPosting -> sayMarkAwaits lang
            NotMatched -> sayMarkNotMatched lang
            Planned
                | Just (lineKey l) == fmap lineKey next -> sayMarkNext lang
                | otherwise -> T.empty
        lastOf' = foldl' (\_ x -> Just x) Nothing
        -- 前の行の期日より後、この行の期日までに効き始めた変更（繰上返済は、それ自身が一つの行になる）
        changesBefore l =
            [ change
            | change <- viewAmendments view
            , TermsAmended on _ <- [recordedAmendment (viewAmendment change)]
            , on <= dueOn l
            , maybe True ((< on) . dueOn) (previousOf l)
            ]
        planned = earlier <> coming
        previousOf l = case takeWhile ((/= lineKey l) . lineKey) planned of
            [] -> Nothing
            before -> Just (last' l before)
        last' = foldl' (\_ x -> x)
        changeRow change@(AmendmentView recorded tx) =
            TimelineRow {
                tlCells =
                    Left
                        ( sayChangeRow
                            lang
                            (T.show (effectiveOn (recordedAmendment recorded)))
                            (reasonToText (amendmentReason recorded))
                            (amendmentText lang (recordedAmendment recorded))
                        )
                , tlFold = Nothing
                , tlIsNext = False
                , tlDetail = [sayChanges lang, amendmentLine lang known change]
                , tlRecordedIn = tx
                , tlEntry = Nothing
                }
        yen = groupDigits . minor
        earlierDetail ls = [sayEarlierDetail lang (length ls)]
        yearDetail ls =
            [ sayYearDetail
                lang
                (moneyText lang (Money (currency (remaining (NE.last ls))) (minor (remaining (NE.last ls)))))
                (T.show (percentOf (sum (fmap (minor . interestAmount) ls)) (sum (fmap (minor . paymentOf) ls))))
            ]
        percentOf part whole
            | whole == 0 = 0 :: Integer
            | otherwise = round (fromInteger (100 * part) / fromInteger whole :: Rational)


-- | 次の期日の回を見せるために開くまとまり。
foldsAround :: ScheduleView -> Set Fold
foldsAround view =
    Set.fromList [PaymentsIn year | Just l <- [nextLine view], (year, _, _) <- [toGregorian (dueOn l)]]
