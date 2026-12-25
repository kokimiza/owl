{- | 予定の回が、実際の入出金でどこまで進んだか（設計書 6.34.3, FR-SCH-006）。

対応付けた仕訳の今の姿から、実績に数えるかを決め、回の状態と残りを導く。保存しない。
-}
module Domain.Contract.Progress
    ( MatchStanding (..)
    , deriveMatchStanding
    , ownsPayment
    , PaymentStatus (..)
    , derivePaymentStatus
    , paidOn
    , owedOn
    , derivePaidBeyondPlan
    )
where

import Data.Time.Calendar (Day)

import Domain.Contract.Schedule
import Domain.Contract.Settlement
import Domain.Shared.Money (Money (..))


-- | 回に対応付けた仕訳の扱い。
data MatchStanding
    = -- | 実績に数える
      MatchCounts
    | -- | 下書きの確定を待っている
      MatchAwaitsPosting
    | -- | 取り消した仕訳か、捨てた下書き。数えない
      MatchLapsed
    | -- | 仕訳の明細が、対応付けた内訳を支えていない。数えず、確認を求める
      MatchUnsupported
    deriving stock (Eq, Show)


-- | 捨てた下書きなら、仕訳は 'Nothing'。
deriveMatchStanding :: FinancingSide -> Maybe SettlingJournal -> Settlement -> MatchStanding
deriveMatchStanding lending found settlement = case found of
    Nothing -> MatchLapsed
    Just journal
        | journalStanding journal == StandsCancelled -> MatchLapsed
        | not (isSupportedBy lending journal settlement) -> MatchUnsupported
        | journalStanding journal == StandsAsDraft -> MatchAwaitsPosting
        | otherwise -> MatchCounts


-- | その回の支払いを受け持っているか。確定を待つ下書きも受け持つ（同じ残りから、二つ目の候補を作らないため）。
ownsPayment :: MatchStanding -> Bool
ownsPayment = (`elem` [MatchCounts, MatchAwaitsPosting])


data PaymentStatus
    = Planned
    | -- | 期日を過ぎたが、対応付けた仕訳がない。支払われたかどうかは分からない
      NotMatched
    | AwaitsPosting
    | PartlyPaid
    | Paid
    | NeedsReview
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | @day@ の時点の、回の状態。
derivePaymentStatus :: Day -> PlannedLine -> [(MatchStanding, Settlement)] -> PaymentStatus
derivePaymentStatus day line matches
    | has MatchUnsupported = NeedsReview
    | has MatchCounts && owedTotal (owedOn line matches) == 0 = Paid
    | has MatchAwaitsPosting = AwaitsPosting
    | has MatchCounts = PartlyPaid
    | dueOn line < day = NotMatched
    | otherwise = Planned
    where
        has standing = any ((== standing) . fst) matches


-- | 確定した仕訳で、その用途に充てた額。
paidOn :: SettlementPurpose -> [(MatchStanding, Settlement)] -> Integer
paidOn purpose matches = sum [settledFor purpose settlement | (MatchCounts, settlement) <- matches]


-- | 確定した仕訳で払われた利息と元本を引いた、回の残り。
owedOn :: PlannedLine -> [(MatchStanding, Settlement)] -> Owed
owedOn line matches = owedFor line [settlement | (MatchCounts, settlement) <- matches]


{- | 予定より多く充てた額（費用・利息・元本の順に、超えたものだけ）。

費用は予定にないので、充てた額をそのまま示す。
-}
derivePaidBeyondPlan :: PlannedLine -> [(MatchStanding, Settlement)] -> [(SettlementPurpose, Money)]
derivePaidBeyondPlan line matches =
    [ (purpose, Money (currency (principal line)) beyond)
    | (purpose, planned) <-
        [(Fees, 0), (Interest, minor (interestAmount line)), (Principal, minor (principal line))]
    , let
        beyond = paidOn purpose matches - planned
    , beyond > 0
    ]
