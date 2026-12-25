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
    )
where

import Data.List (find, sortOn)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day, addGregorianYearsClip)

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
