{- | 前払・前受の期間配分（設計書 6.34.5, FR-SCH-008・009）。

記録した条件から、基準の日までに配った額と未経過の残額を導き、条件と終わりを記録した Tx を添える。
契約から計算した額で、元帳の残高ではない。
-}
module Query.ApportionmentView
    ( ApportionmentView (..)
    , apportionmentViews
    , matchingApportionments
    , allocatedSoFar
    , allocatedThrough
    , remainingWithinYear
    , isRetracted
    )
where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day, addDays)

import Data.Map.Strict qualified as Map

import Domain.Book.State (BookState, bookContracts, bookCounterparties)
import Domain.Book.Transaction (TxHeader (..))
import Domain.Contract
import Domain.Contract.Apportionment
import Domain.Event (DomainEvent (..))
import Domain.Master.Counterparty (counterpartyContent, counterpartyName, findCounterparty)
import Domain.Shared.Id (Id, Kind (..))
import Domain.Shared.Money
import Domain.Shared.Month (withinYearOf)
import Query.ScheduleView (namesContract)


data ApportionmentView = ApportionmentView {
    apportionedContract :: Contract
    , apportionedCounterparty :: Maybe Text
    , apportionmentAsOf :: Apportionment
    -- ^ 時点を指定したら、その日より後の終わりは含まない
    , apportionmentReference :: Day
    , apportionedIn :: Maybe (Id 'KTx)
    , standingChangedIn :: Maybe (Id 'KTx)
    -- ^ 途中の終わりか取消を記録した Tx
    }
    deriving stock (Eq, Show)


{- | 契約の順・番号の順の期間配分。取り消したものも含む。

取消は記録の誤りなので、どの時点から見ても取り消したものとして示す。
-}
apportionmentViews
    :: Day -> Maybe Day -> [(TxHeader, [DomainEvent])] -> BookState -> [ApportionmentView]
apportionmentViews today asOf history state =
    [ ApportionmentView {
        apportionedContract = contract
        , apportionedCounterparty =
            contractCounterparty (contractContent contract)
                >>= fmap (counterpartyName . counterpartyContent) . (`findCounterparty` bookCounterparties state)
        , apportionmentAsOf = standing a
        , apportionmentReference = fromMaybe today asOf
        , apportionedIn = Map.lookup (key contract a) agreed
        , standingChangedIn =
            if apportionmentStatus (standing a) == Apportioning
                then Nothing
                else Map.lookup (key contract a) changed
        }
    | contract <- findAllContracts (bookContracts state)
    , a <- contractApportionments contract
    ]
    where
        key contract a = (contractId contract, apportionmentNumber a)
        standing a = case apportionmentStatus a of
            EndedEarly on _ _ | any (< on) asOf -> a {apportionmentStatus = Apportioning}
            _ -> a
        agreed = recorded \case
            AmountApportioned i n _ -> Just (i, n)
            _ -> Nothing
        -- 終えてから取り消したときは、後の記録
        changed = recorded \case
            ApportionmentEnded i n _ _ _ -> Just (i, n)
            ApportionmentCancelled i n _ -> Just (i, n)
            _ -> Nothing
        recorded about =
            Map.fromList
                [ (one, txId header)
                | (header, events) <- history
                , ContractEvent event <- events
                , Just one <- [about event]
                ]


-- | 題名か取引先の名前に、語を含む契約の期間配分。
matchingApportionments :: Text -> [ApportionmentView] -> [ApportionmentView]
matchingApportionments word =
    filter \view -> namesContract word (apportionedContract view) (apportionedCounterparty view)


isRetracted :: ApportionmentView -> Bool
isRetracted view = case apportionmentStatus (apportionmentAsOf view) of
    ApportionmentRetracted _ -> True
    _ -> False


-- | どの日の終わりまで配ったか。基準の日か、途中で終えたら、その前の日。
allocatedThrough :: ApportionmentView -> Day
allocatedThrough view = case apportionmentStatus (apportionmentAsOf view) of
    EndedEarly on _ _ -> min (addDays (-1) on) (apportionmentReference view)
    _ -> apportionmentReference view


-- | 基準の日の終わりまでに配った額。途中で終えたら、その前の日まで。
allocatedSoFar :: ApportionmentView -> Money
allocatedSoFar view = functionalMoney (rounded (snd (allocatedBy (apportionmentTerms a) (allocatedThrough view))))
    where
        a = apportionmentAsOf view


-- | 未経過の残額のうち、基準の日から 1 年以内に経過する額と、それより後の額。
remainingWithinYear :: ApportionmentView -> (Money, Money)
remainingWithinYear view = (functionalMoney (minor now - minor later), later)
    where
        balance day = apportionmentBalance day (apportionmentAsOf view)
        now = balance (apportionmentReference view)
        later = balance (withinYearOf (apportionmentReference view))
