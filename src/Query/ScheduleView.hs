{- | 返済の予定（設計書 6.34.5, FR-SCH-002・005・009）。

契約に記録した条件と変更から予定表を導き、条件を決めた Tx を添える。
予定と実績は混ぜない。回ごとの状態は、対応付けた仕訳の今の姿から毎回導く。対応付けのない過ぎた回は、
支払われたかどうかを言わない（払われていないとも、払われたとも決めない）。
-}
module Query.ScheduleView
    ( ScheduleView (..)
    , AmendmentView (..)
    , MatchedEntry (..)
    , MatchStanding (..)
    , PaymentStatus (..)
    , PastPayments (..)
    , matchesOf
    , paymentStatus
    , stillOwed
    , paidFor
    , paidBeyondPlan
    , pastPayments
    , scheduleViews
    , matchingSchedules
    , namesContract
    , nextLine
    , plannedBalance
    , principalDue
    , paymentOf
    , comingLines
    , ScheduleWarning (..)
    , scheduleWarnings
    , differingLines
    , PaymentExplanation (..)
    , InterestDifference (..)
    , explainPayment
    , PaymentChoice
    )
where

import Data.List (find, sortOn)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Book.State (BookState, bookContracts, bookCounterparties, bookLedger)
import Domain.Book.Transaction (TxHeader (..))
import Domain.Contract
import Domain.Contract.CounterpartySchedule (CounterpartySchedule (..), RecordedSchedule (..))
import Domain.Contract.Progress
import Domain.Contract.Schedule
import Domain.Contract.Settlement
import Domain.Contract.SettlementService (settlingJournalIn)
import Domain.Deadline (bankBusinessDay)
import Domain.Event (DomainEvent (..))
import Domain.Master.Counterparty (counterpartyContent, counterpartyName, findCounterparty)
import Domain.Shared.Id (Id, Kind (..))
import Domain.Shared.Money (Money (..))


data ScheduleView = ScheduleView {
    viewContract :: Contract
    , viewCounterpartyName :: Maybe Text
    , viewTerms :: FinancingTerms
    , viewAgreedIn :: Maybe (Id 'KTx)
    , viewAmendments :: [AmendmentView]
    , viewReference :: Day
    -- ^ 次の期日と残りを数える基準の日
    , viewLines :: Either [ScheduleError] [PlannedLine]
    , viewMatches :: Map LineKey [MatchedEntry]
    -- ^ 回に対応付けた仕訳（記録した順）
    , viewStatements :: [(RecordedSchedule, Maybe (Id 'KTx))]
    -- ^ 基準の日までに作られた、相手方の予定表（取り消したものも含む）
    , viewSuperseded :: [Int]
    -- ^ 条件が変わったために相手方の予定表を使わなくなり、新しいものを受け取っていない回
    , viewPosition :: Maybe InterestPosition
    -- ^ 基準の日の終わりの、利息の見越し・繰延べ
    }
    deriving stock (Eq, Show)


-- | 回に対応付けた仕訳と、その今の姿。
data MatchedEntry = MatchedEntry {
    matchedSettlement :: Settlement
    , matchedOn :: Maybe Day
    -- ^ 会計日。捨てた下書きなら 'Nothing'
    , matchedStanding :: MatchStanding
    , matchedIn :: Maybe (Id 'KTx)
    -- ^ 対応付けを記録した Tx
    }
    deriving stock (Eq, Show)


data AmendmentView = AmendmentView {
    viewAmendment :: RecordedAmendment
    , viewAmendedIn :: Maybe (Id 'KTx)
    }
    deriving stock (Eq, Show)


{- | 条件を記録した契約の予定。基準の日の次の期日の順に並べる。

時点を指定すると、その日までに適用が始まった変更と繰上返済だけで計算する（当時の条件による予定。PS3）。
-}
scheduleViews :: Day -> Maybe Day -> [(TxHeader, [DomainEvent])] -> BookState -> [ScheduleView]
scheduleViews today asOf history state =
    sortOn
        (\view -> (maybe (Right ()) (Left . dueOn) (nextLine view), contractId (viewContract view)))
        [ viewOf contract agreed
        | contract <- findAllContracts (bookContracts state)
        , Just agreed <- [contractTerms contract]
        ]
    where
        viewOf contract agreed =
            let
                recordedIn = recordings (contractId contract)
                amendments =
                    [ AmendmentView amendment tx
                    | (amendment, tx) <-
                        zip (agreedAmendments agreed) (map Just (drop 1 recordedIn) <> repeat Nothing)
                    , maybe True (effectiveOn (recordedAmendment amendment) <=) asOf
                    ]
                applied = map (recordedAmendment . viewAmendment) amendments
            in
                ScheduleView {
                    viewContract = contract
                    , viewCounterpartyName =
                        contractCounterparty (contractContent contract)
                            >>= fmap (counterpartyName . counterpartyContent) . (`findCounterparty` bookCounterparties state)
                    , viewTerms = agreedTerms agreed
                    , viewAgreedIn = listToMaybe recordedIn
                    , viewAmendments = amendments
                    , viewReference = fromMaybe today asOf
                    , viewLines = agreedSchedule bankBusinessDay asOf agreed
                    , viewMatches =
                        Map.fromListWith
                            (flip (<>))
                            [ (settledLine settlement, [matched])
                            | settlement <- contractSettlements contract
                            , let
                                matched = matchOf (contractId contract) (side (agreedTerms agreed)) settlement
                            , maybe True (\day -> maybe True (<= day) (matchedOn matched)) asOf
                            ]
                    , viewStatements =
                        [ (r, Map.lookup (contractId contract, recordedNumber r) stated)
                        | r <- counterpartySchedules agreed
                        , all (scheduleMadeOn (recordedSchedule r) <=) asOf
                        ]
                    , viewSuperseded = paymentsAwaitingSchedule asOf agreed
                    , viewPosition =
                        either (const Nothing) id $
                            interestPosition bankBusinessDay (agreedTerms agreed) applied (fromMaybe today asOf)
                    }
        matchOf contract lending settlement =
            let
                journal = settlingJournalIn (bookLedger state) (settledBy settlement)
            in
                MatchedEntry {
                    matchedSettlement = settlement
                    , matchedOn = journalOn <$> journal
                    , matchedStanding = deriveMatchStanding lending journal settlement
                    , matchedIn = Map.lookup (contract, settledLine settlement, settledBy settlement) assigned
                    }
        -- 取り消してからもう一度対応付けたときは、後の記録
        assigned =
            Map.fromList
                [ ((i, settledLine settlement, settledBy settlement), txId header)
                | (header, events) <- history
                , ContractEvent (SettlementAssigned i settlement) <- events
                ]
        stated =
            Map.fromList
                [ ((i, n), txId header)
                | (header, events) <- history
                , ContractEvent (CounterpartyScheduleStated i n _) <- events
                ]
        -- 条件・変更・繰上返済を記録した Tx を、契約ごとに記録の順で。条件は最初に一度だけ記録される
        recordings i = Map.findWithDefault [] i recorded
        recorded =
            Map.fromListWith
                (flip (<>))
                [ (i, [txId header])
                | (header, events) <- history
                , ContractEvent event <- events
                , Just i <- [termsRecordedBy event]
                ]
        termsRecordedBy = \case
            ContractTermsAgreed i _ -> Just i
            ContractTermsAmended i _ _ _ -> Just i
            PrepaymentAgreed i _ _ _ -> Just i
            _ -> Nothing


-- | 題名か取引先の名前に、語を含む契約の予定。
matchingSchedules :: Text -> [ScheduleView] -> [ScheduleView]
matchingSchedules word = filter \view -> namesContract word (viewContract view) (viewCounterpartyName view)


-- | 契約の題名か取引先の名前が、語を含むか。
namesContract :: Text -> Contract -> Maybe Text -> Bool
namesContract word contract counterparty =
    any
        (T.isInfixOf (T.toCaseFold (T.strip word)) . T.toCaseFold)
        (contractTitle (contractContent contract) : foldMap pure counterparty)


-- | 基準の日以後の、まだ支払いを記録していない最初の回。基準の日の回は、仕訳を対応付けるまでは支払っていないものとして数える。
nextLine :: ScheduleView -> Maybe PlannedLine
nextLine view = find (\l -> dueOn l >= viewReference view && paymentStatus view l /= Paid) (linesOf view)


linesOf :: ScheduleView -> [PlannedLine]
linesOf = either (const []) id . viewLines


matchesOf :: ScheduleView -> LineKey -> [MatchedEntry]
matchesOf view key = Map.findWithDefault [] key (viewMatches view)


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


-- | 過ぎた回と、基準の日以後の回。
comingLines :: ScheduleView -> ([PlannedLine], [PlannedLine])
comingLines view = span ((< viewReference view) . dueOn) (linesOf view)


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


-- | 回の指し方：当初の番号か、期日。
type PaymentChoice = Either Int Day


-- | 一回の利息の根拠と、前の回から変わった理由。
data PaymentExplanation = PaymentExplanation {
    explainedLine :: PlannedLine
    , explainedPrevious :: Maybe PlannedLine
    -- ^ 比べた前の回（繰上返済の行とは比べない）
    , explainedDifferences :: [InterestDifference]
    , explainedRateChange :: Maybe AmendmentView
    -- ^ 利率を決めた変更。'Nothing' なら契約したときの条件
    , explainedTermsIn :: Maybe (Id 'KTx)
    -- ^ 契約したときの条件を記録した Tx
    }
    deriving stock (Eq, Show)


-- | 前の回と違う、利息の計算の材料（前の回の値と、この回の値）。
data InterestDifference
    = PrincipalDiffers [Money] [Money]
    | RateDiffers [Rational] [Rational]
    | -- | 月数と日数
      PeriodDiffers (Int, Integer) (Int, Integer)
    deriving stock (Eq, Show)


explainPayment :: ScheduleView -> PlannedLine -> PaymentExplanation
explainPayment view l =
    PaymentExplanation {
        explainedLine = l
        , explainedPrevious = previous
        , explainedDifferences = foldMap (`differences` l) previous
        , explainedRateChange =
            listToMaybe
                [ change
                | change <- reverse (viewAmendments view)
                , TermsAmended on (ChangeRate rate) <- [recordedAmendment (viewAmendment change)]
                , on <= dueOn l
                , rate `elem` map segmentRate (counted l)
                ]
        , explainedTermsIn = viewAgreedIn view
        }
    where
        planned = linesOf view
        previous
            | isInstallment (lineKey l) =
                listToMaybe
                    (reverse (filter (isInstallment . lineKey) (takeWhile ((/= lineKey l) . lineKey) planned)))
            | otherwise = Nothing
        counted = filter ((> 0) . yearFraction) . segments . calculation
        differences before after =
            [ PrincipalDiffers a b
            | let
                (a, b) = both segmentPrincipal
            , a /= b
            ]
                <> [ RateDiffers a b
                   | let
                        (a, b) = both segmentRate
                   , a /= b
                   ]
                <> [ PeriodDiffers a b
                   | let
                        (a, b) = (period before, period after)
                   , a /= b
                   ]
            where
                both :: Eq a => (InterestSegment -> a) -> ([a], [a])
                both of' = (distinct (map of' (counted before)), distinct (map of' (counted after)))
        distinct :: Eq a => [a] -> [a]
        distinct = map NE.head . NE.group
        period line =
            ( sum (map segmentMonths (counted line))
            , sum [segmentDays s + segmentLeapDays s | s <- counted line]
            )
