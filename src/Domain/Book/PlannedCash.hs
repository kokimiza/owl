{- | これから起きると分かっている入出金：定期取引の回と、契約の返済の予定（設計書 6.24.7.1、FR-MGT-003、FR-SCH-009）。

同じ支払いを二度数えない（PS8）。

* 確定した仕訳は、現金の残高か未消込明細に入っているので、ここでは数えない。
* 契約に結び付けた定期取引は、契約に返済の予定があれば、予定の側だけを数える。
* 既にある債権債務を消す明細の分は、未消込明細の側で数える。

起点より前の予定で記録のないものは、払ったのに結び付けていないだけかもしれない。払ったとも払っていないとも決めず、
数えなかったことを返す。
-}
module Domain.Book.PlannedCash
    ( PlannedSource (..)
    , PlannedFlow (..)
    , PlannedClaim (..)
    , Uncounted (..)
    , PlannedCash (..)
    , derivePlannedCash
    , isCountedByContract
    )
where

import Data.Map.Strict (Map)
import Data.Maybe (isJust, mapMaybe)
import Data.Set (Set)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book.Account (AccountId, Side (..), deriveNormalSide, findAccount, openItem)
import Domain.Book.StandardChart (StandardGroup (CashAndEquivalents), findStandardGroup)
import Domain.Book.State
import Domain.Contract
import Domain.Contract.Progress
import Domain.Contract.Schedule
import Domain.Contract.Settlement
import Domain.Contract.SettlementService (settlingJournalIn)
import Domain.Deadline (bankBusinessDay)
import Domain.Ledger.JournalEntry
import Domain.Management
import Domain.Management.Tags (Occurrence (..), RecurringId)
import Domain.Master.Counterparty (CounterpartyId)
import Domain.Shared.DateRange (mkDateRange)
import Domain.Shared.Money


data PlannedSource = PlannedByRecurring RecurringId | PlannedByContract ContractId
    deriving stock (Eq, Ord, Show)


-- | 予定の日に動く現金（入金を正、出金を負）。
data PlannedFlow = PlannedFlow {
    plannedOn :: Day
    , plannedAmount :: Integer
    , plannedBy :: PlannedSource
    }
    deriving stock (Eq, Show)


-- | 予定の日に立つ債権・債務（債権を正、債務を負）。現金が動くのは、その決済のとき。
data PlannedClaim = PlannedClaim {
    arisesOn :: Day
    , claimAmount :: Integer
    , claimCounterparty :: Maybe CounterpartyId
    , claimedBy :: PlannedSource
    }
    deriving stock (Eq, Show)


-- | 予定に入れられなかったもの。
data Uncounted
    = -- | 起点より前の、記録のない回（件数）
      PastWithoutRecord PlannedSource Int
    | -- | 金額が決まっていない回（件数）
      AmountUndecided RecurringId Int
    | -- | 定額の支払条件だけがあり、定期取引を結び付けていない契約。ほかの記録と重なるかどうかが分からない
      PaymentWithoutRecurring ContractId
    | -- | 条件から予定を計算できない契約
      ScheduleUnavailable ContractId
    | -- | 機能通貨でない契約
      OtherCurrency ContractId
    deriving stock (Eq, Show)


data PlannedCash = PlannedCash {
    plannedFlows :: [PlannedFlow]
    , plannedClaims :: [PlannedClaim]
    , uncounted :: [Uncounted]
    }
    deriving stock (Eq, Show)


instance Semigroup PlannedCash where
    PlannedCash a b c <> PlannedCash a' b' c' = PlannedCash (a <> a') (b <> b') (c <> c')


instance Monoid PlannedCash where
    mempty = PlannedCash [] [] []


-- | 起点の日から @end@ までの予定。起点の日の、まだ記録していない回を含む。
derivePlannedCash :: Day -> Day -> BookState -> PlannedCash
derivePlannedCash origin end state =
    foldMap (plannedOccurrences origin end state entries) recurrings
        <> foldMap (plannedPayments origin end state linked) (findAllContracts (bookContracts state))
    where
        recurrings = findAllRecurring (bookManagement state)
        entries = occurrenceEntries (bookLedger state)
        linked = Set.fromList (mapMaybe (riContract . recurringContent) recurrings)


-- | その取引の支払いを、契約の返済の予定の側で数えるか（PS8）。
isCountedByContract :: ContractState -> RecurringTransaction -> Bool
isCountedByContract contracts rec =
    isJust (riContract (recurringContent rec) >>= (`findContract` contracts) >>= contractTerms)


-- 定期取引 ----------------------------------------------------------------------

plannedOccurrences
    :: Day -> Day -> BookState -> Map Occurrence JournalEntry -> RecurringTransaction -> PlannedCash
plannedOccurrences origin end state entries rec
    | isCountedByContract (bookContracts state) rec = mempty
    | otherwise = foldMap planned days <> PlannedCash [] [] (past <> undecided)
    where
        source = PlannedByRecurring (recurringId rec)
        entryOf day = Map.lookup (Occurrence (recurringId rec) day) entries
        allDays =
            map occurrenceDay (foldMap (occurrences rec) (mkDateRange (riStartsOn (recurringContent rec)) end))
        isRecorded day = any (\e -> entryStatus e == Posted && accountingDate e <= origin) (entryOf day)
        waiting = filter (not . isRecorded) allDays
        -- 下書きは、確定すれば現金か債権債務が動くと分かっている
        draftOf day = [e | Just e <- [entryOf day], entryStatus e == Draft]
        days = [day | day <- waiting, day >= origin || not (null (draftOf day))]
        past =
            [ PastWithoutRecord source n
            | let
                n = length waiting - length days
            , n > 0
            ]
        undecided =
            [ AmountUndecided (recurringId rec) n
            | let
                n = length (filter (null . movementsOn) days)
            , n > 0
            ]
        planned day = foldMap (effectOf state source (max origin day)) (movementsOn day)
        movementsOn day = case draftOf day of
            e : _ -> Just (map ofLine (journalLines e))
            [] ->
                either (const Nothing) (Just . map ofInput) (occurrenceLines (bookJournalTemplates state) rec day)
        ofLine l = Movement (lineAccount l) (lineSide l) (minor (toMoney (lineAmount l))) (lineCounterparty l)
        ofInput l = Movement (liAccount l) (liSide l) (minor (toMoney (liAmount l))) (liCounterparty l)


data Movement = Movement {
    movedAccount :: AccountId
    , movedSide :: Side
    , movedAmount :: Integer
    , movedWith :: Maybe CounterpartyId
    }


-- | 一つの仕訳が動かす現金と、新しく立つ債権・債務。既にある債権・債務を消す分の現金は除く。
effectOf :: BookState -> PlannedSource -> Day -> [Movement] -> PlannedCash
effectOf state source day movements =
    PlannedCash [PlannedFlow day moved source | moved /= 0] claims []
    where
        cash = findStandardGroup CashAndEquivalents (bookChart state)
        signed m = if movedSide m == Debit then movedAmount m else negate (movedAmount m)
        openItems =
            [ (m, movedSide m == deriveNormalSide account)
            | m <- movements
            , Just account <- [findAccount (movedAccount m) (bookChart state)]
            , openItem account
            ]
        moved =
            sum [signed m | m <- movements, Set.member (movedAccount m) cash]
                + sum [signed m | (m, False) <- openItems]
        claims = [PlannedClaim day (signed m) (movedWith m) source | (m, True) <- openItems]


-- 契約 --------------------------------------------------------------------------

plannedPayments :: Day -> Day -> BookState -> Set ContractId -> Contract -> PlannedCash
plannedPayments origin end state linked contract = case contractTerms contract of
    Nothing ->
        PlannedCash
            []
            []
            [ PaymentWithoutRecurring i
            | not (null (paymentDaysBetween origin end contract))
            , Set.notMember i linked
            ]
    Just agreed
        | currency (openingAmount (opening (agreedTerms agreed))) /= currency (functionalMoney 0) ->
            PlannedCash [] [] [OtherCurrency i]
        | otherwise ->
            either (const (PlannedCash [] [] [ScheduleUnavailable i])) (planned agreed) (schedule agreed)
    where
        i = contractId contract
        source = PlannedByContract i
        schedule = agreedSchedule bankBusinessDay Nothing
        planned agreed payments =
            let
                lending = side (agreedTerms agreed)
                -- 貸した側には、返済が入ってくる
                received amount = if lending == Lent then amount else negate amount
                owed = [(dueOn l, owedTotal (owedOn l (settledAt lending l))) | l <- payments, isAlive (dueOn l)]
                drawn = case opening (agreedTerms agreed) of
                    AtInception day amount | origin < day && day <= end -> [(day, minor (toMoney amount))]
                    _ -> []
            in
                PlannedCash {
                    plannedFlows =
                        [PlannedFlow day (negate (received amount)) source | (day, amount) <- drawn]
                            <> [ PlannedFlow day (received amount) source
                               | (day, amount) <- owed
                               , origin <= day && day <= end
                               , amount > 0
                               ]
                    , plannedClaims = []
                    , uncounted =
                        [ PastWithoutRecord source n
                        | let
                            n = length [() | (day, amount) <- owed, day < origin, amount > 0]
                        , n > 0
                        ]
                    }
        isAlive day = all (day <=) (terminatedOn contract)
        settledAt lending l =
            [ (deriveMatchStanding lending journal settlement, settlement)
            | settlement <- contractSettlements contract
            , settledLine settlement == lineKey l
            , let
                journal = settlingJournalIn (bookLedger state) (settledBy settlement)
            , all ((<= origin) . journalOn) journal
            ]
