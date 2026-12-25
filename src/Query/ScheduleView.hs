{- | 返済の予定（設計書 6.34.5, FR-SCH-002・005・009）。

契約に記録した条件と変更から予定表を導き、条件を決めた Tx を添える。
契約上の予定だけを示す。実際の入出金との対応付けは持たないので、期日を過ぎた回が支払われたかは分からない。
-}
module Query.ScheduleView
    ( ScheduleView (..)
    , AmendmentView (..)
    , scheduleViews
    , matchingSchedules
    , nextLine
    , plannedBalance
    , principalDue
    , paymentOf
    , comingLines
    , ScheduleWarning (..)
    , scheduleWarnings
    , PaymentExplanation (..)
    , InterestDifference (..)
    , explainPayment
    , PaymentChoice
    )
where

import Data.List (find, sortOn)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day, addGregorianYearsClip)

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Book.State (BookState, bookContracts, bookCounterparties)
import Domain.Book.Transaction (TxHeader (..))
import Domain.Contract
import Domain.Contract.Schedule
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
                    , viewLines =
                        deriveSchedule
                            bankBusinessDay
                            (agreedTerms agreed)
                            (map (recordedAmendment . viewAmendment) amendments)
                    }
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
matchingSchedules word = filter \view ->
    any
        (T.isInfixOf (T.toCaseFold (T.strip word)) . T.toCaseFold)
        (contractTitle (contractContent (viewContract view)) : foldMap pure (viewCounterpartyName view))


-- | 基準の日以後の最初の回。基準の日の回は、まだ支払っていないものとして数える。
nextLine :: ScheduleView -> Maybe PlannedLine
nextLine view = find ((>= viewReference view) . dueOn) (either (const []) id (viewLines view))


-- | 基準の日より前の回がすべて予定どおりだったときの、残りの元本。まだ実行していなければ 'Nothing'。
plannedBalance :: ScheduleView -> Maybe Money
plannedBalance view
    | viewReference view < openingOn start = Nothing
    | otherwise = case viewLines view of
        Left _ -> Nothing
        Right planned ->
            Just
                ( foldl'
                    (\_ l -> remaining l)
                    (openingAmount start)
                    (takeWhile ((< viewReference view) . dueOn) planned)
                )
    where
        start = opening (viewTerms view)


-- | 基準の日から 1 年以内に期日が来る元本と、それより後の元本。
principalDue :: ScheduleView -> Maybe (Money, Money)
principalDue view = case viewLines view of
    Left _ -> Nothing
    Right planned ->
        let
            ahead = filter ((>= viewReference view) . dueOn) planned
            withinYear = (<= addGregorianYearsClip 1 (viewReference view)) . dueOn
            total = Money (currency (openingAmount (opening (viewTerms view)))) . sum . map (minor . principal)
        in
            Just (total (filter withinYear ahead), total (filter (not . withinYear) ahead))


-- | 一回の支払額（元本と利息の合計）。
paymentOf :: PlannedLine -> Money
paymentOf l = (principal l) {minor = minor (principal l) + minor (interestAmount l)}


-- | 過ぎた回と、基準の日以後の回。
comingLines :: ScheduleView -> ([PlannedLine], [PlannedLine])
comingLines view = span ((< viewReference view) . dueOn) (either (const []) id (viewLines view))


-- | 条件どおりに計算したら出てきた、気づかずに済ませてはいけない結果。誤りとは判定しない。
data ScheduleWarning
    = -- | 最終回の支払額が、その前の回の 2 倍を超える（毎回の額が、利率や回数に対して足りない）
      FinalPaymentLarger PlannedLine PlannedLine
    | -- | 約束した回数より前に返し終わる：予定の回数と約束した回数
      EndsEarlier Int Int
    deriving stock (Eq, Show)


{- | 予定の注意。

元本を最終回にまとめて返す条件では、最終回が大きいのは約束どおりなので知らせない。
期間を短くする繰上返済をしたときと期日を変えたときは、回数が変わるのは選んだとおりなので知らせない。
-}
scheduleWarnings :: ScheduleView -> [ScheduleWarning]
scheduleWarnings view =
    [ FinalPaymentLarger final before
    | not (any isBullet (repayment terms : [method | ChangeRepayment method <- termsChanges]))
    , final : before : _ <- [reverse regular]
    , minor (paymentOf final) > 2 * minor (paymentOf before)
    ]
        <> [ EndsEarlier (length regular) agreed
           | not (null regular)
           , not shortened
           , length regular < agreed
           ]
    where
        terms = viewTerms view
        changes = map (recordedAmendment . viewAmendment) (viewAmendments view)
        termsChanges = [change | TermsAmended _ change <- changes]
        regular = [l | l <- either (const []) id (viewLines view), isInstallment l]
        agreed = numberOfDues (dueDates terms)
        shortened =
            not (null [() | ChangeDueDates _ <- termsChanges])
                || not (null [() | PrincipalPrepaid _ (Prepayment {prepaymentEffect = KeepPayment}) <- changes])
        isBullet = \case
            Bullet -> True
            _ -> False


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
        planned = either (const []) id (viewLines view)
        previous
            | isInstallment l =
                listToMaybe (reverse (filter isInstallment (takeWhile ((/= lineKey l) . lineKey) planned)))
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


isInstallment :: PlannedLine -> Bool
isInstallment l = case lineKey l of
    Installment _ -> True
    _ -> False
