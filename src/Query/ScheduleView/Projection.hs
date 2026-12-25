-- | 帳簿の記録から、契約ごとの予定を組み立てる
module Query.ScheduleView.Projection
    ( scheduleViews
    , matchingSchedules
    , namesContract
    )
where

import Data.List (sortOn)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map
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
import Query.ScheduleView.Payment
import Query.ScheduleView.View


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
