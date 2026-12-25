{- | 資金繰り予測の材料：ある日の時点の未消込明細・決済の履歴・現金の残高（設計書 6.24.7）。

どれも、その日までに起きたことだけから作る。過去の日を渡せば、その時点で分かっていたことによる検証に使える。
-}
module Query.ManagementView.Forecast.Input
    ( receivablesAndPayables
    , forecastItemsOn
    , claimItemsOn
    , settlementHistoryOn
    , counterpartyLabel
    , CashMovement (..)
    , cashMovements
    , cashBalanceOn
    , monthlyCashBefore
    )
where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day, diffDays)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Book
    ( BookState
    , bookChart
    , bookClearing
    , bookCounterparties
    , bookLedger
    , bookManagement
    )
import Domain.Book.PlannedCash (PlannedClaim (..))
import Domain.Book.StandardChart (StandardGroup (..), findStandardGroup)
import Domain.Clearing
    ( OpenItemKind (..)
    , Outstanding (..)
    , isSettled
    , outstandingLine
    , outstandingOn
    , outstandingRemaining
    )
import Domain.Ledger.JournalEntry
    ( accountingDate
    , findPostedEntries
    , journalLines
    , lineAccount
    , lineAmount
    , lineCounterparty
    , lineDueDate
    , signedAmount
    )
import Domain.Management (effectiveTags)
import Domain.Management.Tags (LineTags (tagDepartment), PeriodKey, periodKeyOfDay, shiftPeriodKey)
import Domain.Master.Counterparty
    ( CounterpartyId
    , CounterpartyInput (counterpartyRoles)
    , CounterpartyRole (..)
    , counterpartyContent
    , counterpartyId
    , counterpartyName
    , findAllCounterparties
    , findCounterparty
    )
import Domain.Shared.IdResolution (displayIdAmong)
import Domain.Shared.Money (minor, toMoney)
import Query.Forecast (ForecastItem (..), SettlementObservation (..), SettlementSegment (..))
import Query.ManagementView.Forecast.Covariate
import Query.ManagementView.Forecast.Due
import Query.ManagementView.Selection


-- | その日の時点の、選んだ科目・部門の発生側の明細（決済し終えたものを含む）。
receivablesAndPayables :: ManagementSelection -> BookState -> Day -> [Outstanding]
receivablesAndPayables selection state day =
    [ item
    | item <- outstandingOn (bookChart state) (bookLedger state) (bookClearing state) day
    , outstandingKind item == Origination
    , let
        line = outstandingJournalLine item
        department = tagDepartment (effectiveTags (bookManagement state) (outstandingEntry item) line)
    , all (== lineAccount line) (selAccount selection)
    , all ((== department) . Just) (selDepartment selection)
    ]


-- | 予測の対象：その日の時点で残りのある明細。債務は負の金額にする。
forecastItemsOn :: CounterpartyPast -> BookState -> Day -> [Outstanding] -> [ForecastItem]
forecastItemsOn past state day items =
    [ ForecastItem {
        fiId = T.show (outstandingLine item)
        , fiAmount =
            if isOwed item
                then negate (outstandingRemaining item)
                else outstandingRemaining item
        , fiStartsIn = 0
        , fiAge = max 0 (daysSince item day)
        , fiDueIn = weeksUntilDue day due
        , fiDueBasis = basis
        , fiCovariates = covariatesOf past day item
        , fiCounterparty = counterparty
        , fiSegment = segment
        }
    | item <- items
    , not (isSettled item)
    , let
        line = outstandingJournalLine item
        counterparty = lineCounterparty line
        segment = settlementSegment state (isOwed item) counterparty
        (due, basis) =
            dueOrAssumed terms segment counterparty (accountingDate (outstandingEntry item)) (lineDueDate line)
    ]
    where
        terms = termsOf state items


-- | その日までに立った債権・債務の、期日までの日数。
termsOf :: BookState -> [Outstanding] -> UsualTerms
termsOf state items =
    usualTerms
        [ ( settlementSegment state (isOwed item) counterparty
          , counterparty
          , accountingDate (outstandingEntry item)
          , due
          )
        | item <- items
        , let
            line = outstandingJournalLine item
            counterparty = lineCounterparty line
        , Just due <- [lineDueDate line]
        ]


-- | 決済までの日数の履歴。残りのある明細は、その日まで決済されていないこと（打切り）だけが分かっている。
settlementHistoryOn
    :: CounterpartyPast -> BookState -> Day -> [Outstanding] -> [SettlementObservation]
settlementHistoryOn past state day items =
    [ SettlementObservation {
        soId = T.show (outstandingLine item)
        , soCounterparty = lineCounterparty line
        , soSegment = settlementSegment state (isOwed item) (lineCounterparty line)
        , soAmount = minor (toMoney (lineAmount line))
        , soDuration = max 1 (daysSince item lastDay)
        , soSettled = isSettled item
        , soCovariates = covariatesOf past day item
        }
    | item <- items
    , let
        line = outstandingJournalLine item
        lastDay = if isSettled item then fromMaybe day (outstandingLastSettledOn item) else day
    ]


covariatesOf :: CounterpartyPast -> Day -> Outstanding -> [Double]
covariatesOf past day item =
    settlementCovariates
        past
        day
        Arisen {
            arisenOn = accountingDate (outstandingEntry item)
            , arisenAmount = minor (toMoney (lineAmount line))
            , arisenDue = lineDueDate line
            , arisenOwed = isOwed item
            , arisenWith = lineCounterparty line
            }
    where
        line = outstandingJournalLine item


-- | 決済時期を一緒に推定する範囲。@owed@ は、こちらが払う側か。
settlementSegment :: BookState -> Bool -> Maybe CounterpartyId -> SettlementSegment
settlementSegment state owed counterparty
    | isOther = if owed then ToOthers else FromOthers
    | otherwise = if owed then ToSuppliers else FromCustomers
    where
        isOther = case counterparty >>= (`findCounterparty` bookCounterparties state) of
            Just known -> all (== Other) (counterpartyRoles (counterpartyContent known))
            Nothing -> False


daysSince :: Outstanding -> Day -> Int
daysSince item day = fromIntegral (diffDays day (accountingDate (outstandingEntry item)))


-- | 予定の日に立つ債権・債務（定期取引の掛けの回）。@known@ は、期日のみなし方の材料にする、その日までの明細。
claimItemsOn
    :: CounterpartyPast -> BookState -> Day -> [Outstanding] -> [PlannedClaim] -> [ForecastItem]
claimItemsOn past state day known claims =
    [ ForecastItem {
        fiId = T.show (claimedBy claim) <> T.show (arisesOn claim)
        , fiAmount = claimAmount claim
        , fiStartsIn = fromIntegral (diffDays (arisesOn claim) day)
        , fiAge = 0
        , fiDueIn = weeksUntilDue day due
        , fiDueBasis = basis
        , fiCovariates =
            settlementCovariates
                past
                day
                (Arisen (arisesOn claim) (abs (claimAmount claim)) Nothing owed counterparty)
        , fiCounterparty = counterparty
        , fiSegment = segment
        }
    | claim <- claims
    , let
        owed = claimAmount claim < 0
        counterparty = claimCounterparty claim
        segment = settlementSegment state owed counterparty
        (due, basis) = dueOrAssumed terms segment counterparty (arisesOn claim) Nothing
    ]
    where
        terms = termsOf state known


-- | 期日までの週数（過ぎていれば 0 以下）。
weeksUntilDue :: Day -> Day -> Int
weeksUntilDue day due
    | days > 0 = (days - 1) `div` 7 + 1
    | otherwise = days `div` 7
    where
        days = fromIntegral (diffDays due day)


-- | 画面に出す取引先の名前。同じ名前の取引先がほかにあれば、識別子を添えて見分けられるようにする。
counterpartyLabel :: BookState -> CounterpartyId -> Text
counterpartyLabel state = \i -> case findCounterparty i counterparties of
    Nothing -> display i
    Just known
        | Map.findWithDefault (0 :: Int) (nameOf known) sameNames > 1 -> nameOf known <> " " <> display i
        | otherwise -> nameOf known
    where
        counterparties = bookCounterparties state
        everyone = findAllCounterparties counterparties
        nameOf = counterpartyName . counterpartyContent
        sameNames = Map.fromListWith (+) [(nameOf c, 1) | c <- everyone]
        display = displayIdAmong (map counterpartyId everyone)


-- | 現金・預金の増減一件。
data CashMovement = CashMovement {
    movedOn :: Day
    , movedAmount :: Integer
    }
    deriving stock (Eq, Show)


cashMovements :: BookState -> [CashMovement]
cashMovements state =
    [ CashMovement (accountingDate entry) (signedAmount line)
    | entry <- findPostedEntries (bookLedger state)
    , line <- journalLines entry
    , Set.member (lineAccount line) accounts
    ]
    where
        accounts = findStandardGroup CashAndEquivalents (bookChart state)


cashBalanceOn :: [CashMovement] -> Day -> Integer
cashBalanceOn movements day = sum [movedAmount m | m <- movements, movedOn m <= day]


{- | 最初に動きのあった月から、@day@ の前の月までの、月ごとの現金の増減。
@day@ の月は途中なので入れない。動きのなかった月は 0 とし、月の並びに隙間を作らない。
-}
monthlyCashBefore :: Day -> [CashMovement] -> [(PeriodKey, Integer)]
monthlyCashBefore day movements =
    [ (month, Map.findWithDefault 0 month byMonth)
    | start <- take 1 (Map.keys byMonth)
    , month <- takeWhile (< periodKeyOfDay day) (iterate (shiftPeriodKey 1) start)
    ]
    where
        byMonth = Map.fromListWith (+) [(periodKeyOfDay (movedOn m), movedAmount m) | m <- movements]
