-- | 回の状態・残り・次の期日と、注意
module Query.ScheduleView.Payment
    ( nextLine
    , matchesFor
    , stillOwed
    , paidFor
    , paymentStatus
    , paidBeyondPlan
    , PastPayments (..)
    , pastPayments
    , plannedBalance
    , principalDue
    , totalPrincipalDue
    , comingLines
    , amendmentsByLine
    , ScheduleWarning (..)
    , scheduleWarnings
    , differingLines
    )
where

import Data.List (find)
import Data.Map.Strict (Map)

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Contract
import Domain.Contract.Progress
import Domain.Contract.Schedule
import Domain.Contract.Settlement
import Domain.Shared.Money
    ( Money (..)
    , functionalMoney
    )
import Query.ScheduleView.View


-- | 基準の日以後の、まだ支払いを記録していない最初の回。基準の日の回は、仕訳を対応付けるまでは支払っていないものとして数える。
nextLine :: ScheduleView -> Maybe PlannedLine
nextLine view = find (\l -> dueOn l >= viewReference view && paymentStatus view l /= Paid) (linesOf view)


-- | 回に対応付けた仕訳の扱いと、充てた内訳。
matchesFor :: ScheduleView -> PlannedLine -> [(MatchStanding, Settlement)]
matchesFor view l = [(matchedStanding m, matchedSettlement m) | m <- matchesOf view (lineKey l)]


stillOwed :: ScheduleView -> PlannedLine -> Owed
stillOwed view l = owedOn l (matchesFor view l)


-- | 確定した仕訳で、その用途に充てた額。
paidFor :: SettlementPurpose -> ScheduleView -> PlannedLine -> Integer
paidFor purpose view = paidOn purpose . matchesFor view


paymentStatus :: ScheduleView -> PlannedLine -> PaymentStatus
paymentStatus view l = derivePaymentStatus (viewReference view) l (matchesFor view l)


paidBeyondPlan :: ScheduleView -> PlannedLine -> [(SettlementPurpose, Money)]
paidBeyondPlan view l = derivePaidBeyondPlan l (matchesFor view l)


-- | 期日を過ぎた回の、状態ごとの件数と、まだ払われたと言えない額。過ぎた回がなければ 'Nothing'。
data PastPayments = PastPayments {
    pastCounts :: Map PaymentStatus Int
    , pastOutstanding :: Money
    }
    deriving stock (Eq, Show)


pastPayments :: ScheduleView -> Maybe PastPayments
pastPayments view = case fst (comingLines view) of
    [] -> Nothing
    past@(l : _) ->
        Just
            PastPayments {
                pastCounts = Map.fromListWith (+) [(paymentStatus view x, 1) | x <- past]
                , pastOutstanding =
                    Money (currency (principal l)) (sum (map (owedTotal . stillOwed view) past))
                }


-- | 基準の日より前の回がすべて予定どおりだったときの、残りの元本。まだ実行していなければ 'Nothing'。
plannedBalance :: ScheduleView -> Maybe Money
plannedBalance view = either (const Nothing) (deriveBalanceOn (viewReference view) (viewTerms view)) (viewLines view)


-- | 基準の日から 1 年以内に期日が来る元本と、それより後の元本。
principalDue :: ScheduleView -> Maybe (Money, Money)
principalDue view =
    either
        (const Nothing)
        (Just . derivePrincipalDue (viewReference view) (viewTerms view))
        (viewLines view)


{- | 貸付か借入のそれぞれで、期日の来る元本の合計（1 年以内・1 年超）。

計算できない予定は含めない。数える予定が一つもなければ 'Nothing'。
-}
totalPrincipalDue :: FinancingSide -> [ScheduleView] -> Maybe (Money, Money)
totalPrincipalDue lending views =
    (\known -> (total fst known, total snd known))
        <$> NE.nonEmpty [due | view <- views, side (viewTerms view) == lending, Just due <- [principalDue view]]
    where
        total part = functionalMoney . sum . fmap (minor . part)


-- | 過ぎた回と、基準の日以後の回。
comingLines :: ScheduleView -> ([PlannedLine], [PlannedLine])
comingLines view = span ((< viewReference view) . dueOn) (linesOf view)


{- | 前の行の期日より後、その行の期日までに効き始めた条件の変更を、行ごとに示す。
繰上返済は、それ自身が一つの行になるので含めない。
-}
amendmentsByLine :: ScheduleView -> Map LineKey [AmendmentView]
amendmentsByLine view =
    Map.fromList
        [ (lineKey l, changes)
        | (previous, l) <- zip (Nothing : map Just planned) planned
        , let
            changes =
                [ change
                | change <- viewAmendments view
                , TermsAmended on _ <- [recordedAmendment (viewAmendment change)]
                , on <= dueOn l
                , maybe True ((< on) . dueOn) previous
                ]
        , not (null changes)
        ]
    where
        planned = linesOf view


-- | 条件どおりに計算したら出てきた、気づかずに済ませてはいけない結果。誤りとは判定しない。
data ScheduleWarning
    = -- | 最終回の支払額が、その前の回の 2 倍を超える（毎回の額が、利率や回数に対して足りない）
      FinalPaymentLarger PlannedLine PlannedLine
    | -- | 約束した回数より前に返し終わる：予定の回数と約束した回数
      EndsEarlier Int Int
    | -- | 条件の変更でなくなった回に、仕訳が対応付いたまま残っている（件数）
      MatchesLeftBehind Int
    | -- | 相手方の予定表が、計算と違う回の数
      PaymentsDiffer Int
    | -- | 条件が変わり、相手方の新しい予定表がない。計算の額を示している最初の回
      NewScheduleNeeded Int
    deriving stock (Eq, Show)


scheduleWarnings :: ScheduleView -> [ScheduleWarning]
scheduleWarnings view =
    [ FinalPaymentLarger final before
    | Just (final, before) <- [findLargerFinalPayment terms changes planned]
    ]
        <> [EndsEarlier number agreed | Just (number, agreed) <- [findEarlierEnd terms changes planned]]
        <> [MatchesLeftBehind leftBehind | leftBehind > 0]
        <> [PaymentsDiffer differing | differing > 0]
        <> [NewScheduleNeeded first' | first' : _ <- [viewSuperseded view]]
    where
        terms = viewTerms view
        changes = map (recordedAmendment . viewAmendment) (viewAmendments view)
        planned = linesOf view
        differing = length (differingLines view)
        present = Set.fromList (map lineKey planned)
        leftBehind =
            length
                [ m
                | Right _ <- [viewLines view]
                , (key, ms) <- Map.toList (viewMatches view)
                , key `Set.notMember` present
                , m <- ms
                , matchedStanding m /= MatchLapsed
                ]


-- | 相手方の予定表の金額か期日が、計算と違う回。
differingLines :: ScheduleView -> [(PlannedLine, ComputedFigure)]
differingLines view = [(l, computed) | l <- linesOf view, Just computed <- [differsFromComputed l]]
