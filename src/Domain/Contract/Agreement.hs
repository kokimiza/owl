-- | 合意した返済の条件と、その変更・相手方の予定表の履歴。
module Domain.Contract.Agreement
    ( AgreedTerms (..)
    , RecordedAmendment (..)
    , agreedSchedule
    , paymentsAwaitingSchedule
    , changesBy
    , schedulesBy
    , nextScheduleNumber
    )
where

import Data.Data (Data)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Domain.Contract.CounterpartySchedule
import Domain.Contract.Schedule
import Domain.Shared.Reason (Reason)


{- | 合意した返済の条件と、その後の変更（記録した順。設計書 6.34）。
利息の計算の約束も、契約ごとの条件としてここに記録する（DEC-045）。
-}
data AgreedTerms = AgreedTerms {
    agreedTerms :: FinancingTerms
    , agreedAmendments :: [RecordedAmendment]
    , counterpartySchedules :: [RecordedSchedule]
    -- ^ 相手方の返済予定表（番号の順。取り消したものも残る）
    }
    deriving stock (Data, Eq, Generic, Show)


data RecordedAmendment = RecordedAmendment {
    recordedAmendment :: Amendment
    , amendmentReason :: Reason
    }
    deriving stock (Data, Eq, Generic, Show)


{- | 条件・変更・相手方の予定表から導いた予定。

時点を指定すると、その日までに適用が始まった変更と、その日までに作られた予定表だけを使う。
-}
agreedSchedule
    :: BusinessCalendar -> Maybe Day -> AgreedTerms -> Either [ScheduleError] [PlannedLine]
agreedSchedule calendar asOf agreed =
    applyCounterpartySchedules changes (schedulesBy asOf agreed)
        <$> deriveSchedule calendar (agreedTerms agreed) (map snd changes)
    where
        changes = changesBy asOf agreed


-- | 条件が変わったために相手方の予定表を使わなくなり、新しいものを受け取っていない回。
paymentsAwaitingSchedule :: Maybe Day -> AgreedTerms -> [Int]
paymentsAwaitingSchedule asOf agreed = supersededPayments (changesBy asOf agreed) (schedulesBy asOf agreed)


-- | その日までに適用が始まった変更と、記録した順の番号。
changesBy :: Maybe Day -> AgreedTerms -> [(Int, Amendment)]
changesBy asOf agreed =
    [ (order, change)
    | (order, change) <- zip [0 ..] (map recordedAmendment (agreedAmendments agreed))
    , all (effectiveOn change <=) asOf
    ]


schedulesBy :: Maybe Day -> AgreedTerms -> [RecordedSchedule]
schedulesBy asOf agreed = [r | r <- counterpartySchedules agreed, all (scheduleMadeOn (recordedSchedule r) <=) asOf]


nextScheduleNumber :: AgreedTerms -> Int
nextScheduleNumber = (+ 1) . maximum . (0 :) . map recordedNumber . counterpartySchedules
