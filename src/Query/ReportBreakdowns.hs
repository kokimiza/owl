{- | 確定した報告書の寄与明細を、記録した履歴から計算し直す（設計書 6.12.5）。

報告書は寄与明細を持たない。基準 Tx の時点の台帳から計算し、確定したときの要約と合うものだけを示す。
-}
module Query.ReportBreakdowns
    ( ReportBreakdowns
    , noBreakdowns
    , reportBreakdowns
    , findBreakdown
    , alongside
    )
where

import Data.Map.Strict (Map)
import Data.Set (Set)
import GHC.Conc (par)

import Data.Map.Lazy qualified as Lazy
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book
    ( BookState
    , Lineage (..)
    , TxHeader (..)
    , bookChart
    , bookLedger
    , bookYears
    , emptyBookState
    , excludedTxs
    , linearize
    , txParents
    )
import Domain.Event (DomainEvent (..))
import Domain.Reporting (Breakdown, FinalizedReport, ReportId)
import Domain.Shared.Id (Id, Kind (KTx))
import Query.History (RecordedAt (..), historyAt, isChain)

import Domain.Book.State qualified as BookState
import Domain.Reporting qualified as Report


-- | 報告書ごとの寄与明細。求めた報告書の分だけを計算する。
newtype ReportBreakdowns = ReportBreakdowns (Map ReportId (Maybe Breakdown))
    deriving stock (Eq, Show)


-- | 履歴がなく、どの報告書の寄与明細も計算できない。
noBreakdowns :: ReportBreakdowns
noBreakdowns = ReportBreakdowns Map.empty


-- | 確定したときの寄与明細。計算し直せないか、確定したときの要約と合わなければ 'Nothing'。
findBreakdown :: ReportBreakdowns -> ReportId -> Maybe Breakdown
findBreakdown (ReportBreakdowns found) i = Map.findWithDefault Nothing i found


{- | 一つが要るならすべてが要る照会のために、一つを求めたら、ほかも空いたコアで同時に計算し始める。答えは変わらない
（10 万件の帳簿で 1 通に約 0.3 秒かかる。設計書 12.4）。
-}
alongside :: ReportBreakdowns -> ReportBreakdowns
alongside (ReportBreakdowns found) = ReportBreakdowns (Lazy.map (\wanted -> foldr par wanted found) found)


reportBreakdowns :: [(TxHeader, [DomainEvent])] -> ReportBreakdowns
reportBreakdowns history =
    ReportBreakdowns
        (Lazy.fromList [(Report.finalizedId report, reproduced report) | report <- reports])
    where
        reports = [report | (_, events) <- history, ReportEvent (Report.ReportFinalized report) <- events]
        books = booksAt (Set.fromList (map baseOf reports)) history
        reproduced :: FinalizedReport -> Maybe Breakdown
        reproduced report = do
            book <- Map.findWithDefault Nothing (baseOf report) books
            Report.reproduceBreakdown
                (Report.ReportContext (bookChart book) (bookLedger book) (bookYears book) (baseOf report) [])
                report
        baseOf = Report.reportAt . Report.finalizedSpec


{- | それぞれの Tx の時点の帳簿。報告書の計算が読む科目表・仕訳・会計年度だけを反映する。

線形化した並びの途中の状態は、そこまでの末端がその Tx だけなら、その Tx の時点の帳簿に等しい。一度の再生で、できるだけ
多くの時点を得て、残り（分岐の途中など）だけを祖先から作る。後の解決で外した Tx は、残した系列の後に並ぶので、
その間は末端が二つ以上あり、外した記録を欠いた帳簿を、その Tx の時点のものとはしない。
-}
booksAt :: Set (Id 'KTx) -> [(TxHeader, [DomainEvent])] -> Map (Id 'KTx) (Maybe BookState)
booksAt bases history
    | Set.null bases = Map.empty
    | otherwise = Lazy.fromSet (\base -> maybe (rebuilt base) Just (Map.lookup base passed)) bases
    where
        rebuilt base = either (const Nothing) (Just . replayedFor) (historyAt (AtTransaction base) history)
        passed = either (const Map.empty) booksPassed (inOrder history)
        booksPassed ordered = seenBooks (foldl' (pass (excludedTxs (map fst ordered))) start ordered)
        start = Passing emptyBookState Set.empty Map.empty
        pass excluded (Passing book tips seen) (header, events) =
            Passing book' tips' (if settled then Map.insert tx book' seen else seen)
            where
                tx = txId header
                !book'
                    | tx `Set.member` excluded = book
                    | otherwise = reflect book events
                !tips' = Set.insert tx (foldr Set.delete tips (txParents (txLink header)))
                settled = tx `Set.member` bases && Set.size tips' == 1


-- | 並びの途中：帳簿・末端・得た時点の帳簿。
data Passing = Passing !BookState !(Set (Id 'KTx)) !(Map (Id 'KTx) BookState)


seenBooks :: Passing -> Map (Id 'KTx) BookState
seenBooks (Passing _ _ seen) = seen


replayedFor :: [(TxHeader, [DomainEvent])] -> BookState
replayedFor ordered = foldl' step emptyBookState ordered
    where
        excluded = excludedTxs (map fst ordered)
        step book (header, events)
            | txId header `Set.member` excluded = book
            | otherwise = reflect book events


reflect :: BookState -> [DomainEvent] -> BookState
reflect = foldl' \book event -> case event of
    AccountEvent _ -> BookState.applyEvent book event
    PeriodEvent _ -> BookState.applyEvent book event
    JournalEvent _ -> BookState.applyEvent book event
    _ -> book


inOrder :: [(TxHeader, [DomainEvent])] -> Either () [(TxHeader, [DomainEvent])]
inOrder history
    | isChain headers = Right history
    | otherwise = case linearize headers of
        Left _ -> Left ()
        Right lineage -> Right [(h, Map.findWithDefault [] (txId h) eventsOf) | h <- lineageOrder lineage]
    where
        headers = map fst history
        eventsOf = Map.fromList [(txId h, events) | (h, events) <- history]
