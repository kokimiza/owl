{- | 相手方から受け取った返済予定表（設計書 6.34.4, FR-SCH-003, PS9）。

相手方の主張という事実なので、証憑とともに記録する。回ごとの金額は契約上の予定として使い、
OWL の計算は比べるために残す。違っていても、どちらが誤りとも判定しない。
-}
module Domain.Contract.CounterpartySchedule
    ( StatedPayment (..)
    , CounterpartySchedule (..)
    , RecordedSchedule (..)
    , CounterpartyScheduleError (..)
    , validateCounterpartySchedule
    , applyCounterpartySchedules
    , supersededPayments
    )
where

import Data.Data (Data)
import Data.List (mapAccumL, sortOn)
import Data.List.NonEmpty (NonEmpty, toList)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, isNothing)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Contract.Schedule
import Domain.Evidence (EvidenceId)
import Domain.Shared.Money (Money (..))
import Domain.Shared.Reason (Reason)


-- | 予定表の一回。番号は、契約の当初の回の番号。
data StatedPayment = StatedPayment {
    statedNumber :: Int
    , statedDueOn :: Day
    , statedPrincipal :: Money
    , statedInterest :: Money
    , statedRemaining :: Maybe Money
    -- ^ 予定表に残高の欄がなければ 'Nothing'
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 受け取った予定表。相手方が作った日より前の時点の予定には使わない。
data CounterpartySchedule = CounterpartySchedule {
    scheduleMadeOn :: Day
    , scheduleEvidence :: EvidenceId
    , statedPayments :: NonEmpty StatedPayment
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 契約に記録した予定表。番号は契約ごとに 1 からで、取り消した番号も使い回さない。
data RecordedSchedule = RecordedSchedule {
    recordedNumber :: Int
    , recordedSchedule :: CounterpartySchedule
    , amendmentsBefore :: Int
    -- ^ 記録したときまでに記録していた条件の変更の件数。それより後の変更は、この予定表に織り込まれていない
    , withdrawnFor :: Maybe Reason
    }
    deriving stock (Data, Eq, Generic, Show)


data CounterpartyScheduleError
    = StatedAmountNegative Int
    | -- | 回の番号か期日が、前の行より後になっていない
      StatedOutOfOrder Int
    | -- | 契約の条件から導いた予定にない回
      StatedOutsidePlan Int
    | NoSuchCounterpartySchedule Int
    | CounterpartyScheduleAlreadyWithdrawn Int
    deriving stock (Data, Eq, Generic, Show)


-- | 金額が計算と違うことは、誤りとしない。
validateCounterpartySchedule :: [PlannedLine] -> CounterpartySchedule -> [CounterpartyScheduleError]
validateCounterpartySchedule planned schedule =
    [ StatedAmountNegative (statedNumber p)
    | p <- payments
    , any ((< 0) . minor) (statedPrincipal p : statedInterest p : foldMap pure (statedRemaining p))
    ]
        <> [ StatedOutOfOrder (statedNumber later)
           | (earlier, later) <- zip payments (drop 1 payments)
           , statedNumber later <= statedNumber earlier || statedDueOn later <= statedDueOn earlier
           ]
        <> [StatedOutsidePlan (statedNumber p) | p <- payments, statedNumber p `Set.notMember` known]
    where
        payments = toList (statedPayments schedule)
        known = Set.fromList [n | Installment n <- map lineKey planned]


{- | 予定の回を、相手方の金額に置き換える。計算した額は 'computedFigure' に残す。

条件の変更が効き始めた後の回には、変更を記録した後に受け取った予定表だけを使う。
なければ計算に戻す（古い予定表の金額を使い続けない）。変更は記録した順で、記録した順の番号を添える。
-}
applyCounterpartySchedules
    :: [(Int, Amendment)] -> [RecordedSchedule] -> [PlannedLine] -> [PlannedLine]
applyCounterpartySchedules changes recorded planned = snd (mapAccumL balanced Nothing (sortOn dueOn (map stated planned)))
    where
        inForce = paymentsInForce changes recorded
        stated l = case lineKey l of
            Installment n | Just (from, p) <- Map.lookup n inForce -> replaced from p l
            _ -> l
        replaced from p l =
            l {
                dueOn = statedDueOn p
                , dueUncertain = False
                , principal = statedPrincipal p
                , interestAmount = statedInterest p
                , computedFigure =
                    Just
                        ComputedFigure {
                            replacedBy = from
                            , computedDueOn = dueOn l
                            , computedPrincipal = principal l
                            , computedInterest = interestAmount l
                            , computedRemaining = remaining l
                            }
                }
        -- 残高の欄がなければ、前の回の残りから、相手方の元本を引く
        balanced before l =
            let
                start = fromMaybe (add (remaining l) (maybe (principal l) computedPrincipal (computedFigure l))) before
                left = case (computedFigure l, lineKey l) of
                    (Just _, Installment n)
                        | Just (_, p) <- Map.lookup n inForce ->
                            fromMaybe (Money (currency start) (minor start - minor (principal l))) (statedRemaining p)
                    _ -> remaining l
            in
                (Just left, l {remaining = left})
        add a b = Money (currency a) (minor a + minor b)


-- | 条件が変わったために使わなくなり、新しい予定表も受け取っていない回。
supersededPayments :: [(Int, Amendment)] -> [RecordedSchedule] -> [Int]
supersededPayments changes recorded =
    Set.toAscList
        (Set.difference (Map.keysSet everStated) (Map.keysSet (paymentsInForce changes recorded)))
    where
        everStated = paymentsInForce [] recorded


-- | 回の番号ごとの、使う予定表。後に記録したものを優先する。
paymentsInForce :: [(Int, Amendment)] -> [RecordedSchedule] -> Map Int (Int, StatedPayment)
paymentsInForce changes recorded =
    Map.fromListWith
        later
        [ (statedNumber p, (recordedNumber r, p))
        | r <- recorded
        , isNothing (withdrawnFor r)
        , p <- toList (statedPayments (recordedSchedule r))
        , all (\(order, change) -> order < amendmentsBefore r || precedes p change) changes
        ]
    where
        later new@(a, _) old@(b, _) = if a >= b then new else old
        -- 条件の変更は適用開始日の回から効く。同じ日の繰上返済は、その日の回を払った後に効く
        precedes p = \case
            TermsAmended day _ -> statedDueOn p < day
            PrincipalPrepaid day _ -> statedDueOn p <= day
