-- | 後発事象の日付の関係（設計書 6.17.9, FR-RPT-027）。分類は判断せず、日付の関係だけを示す。
module Query.SubsequentEventView
    ( SubsequentEvent (..)
    , SubsequentEventView (..)
    , SubsequentEventError (..)
    , SinceApproval (..)
    , subsequentEvents
    )
where

import Data.Bifunctor (first)
import Data.Maybe (isNothing, listToMaybe)
import Data.Time.Calendar (Day)

import Data.List.NonEmpty qualified as NonEmpty
import Data.Set qualified as Set

import Domain.Book (BookState, TxHeader (..), bookFacts, bookReports)
import Domain.Event (DomainEvent (ReportEvent))
import Domain.Fact (FactId, KnownOn (..), findFact)
import Domain.Reporting (ReportId)
import Domain.Shared.DateRange (rangeEnd)
import Domain.Shared.Id (Id, Kind (KTx))
import Query.History (RecordedAt (..), asRecordedAt)

import Domain.Fact qualified as Fact
import Domain.Reporting qualified as Report


data SubsequentEvent
    = -- | 決算日の後に発生した事実（発生日）
      OccurredAfter FactId Day
    | -- | 決算日の後に知った事実（知った日と、それが申告か既定値か）
      KnownAfter FactId KnownOn
    deriving stock (Eq, Show)


-- | 承認を記録した後に変わったこと。一覧は書き換えず、別に示す。
data SinceApproval
    = -- | 発生日が動いた（承認のときの日と、いまの日）
      MovedSince FactId Day Day
    | RetractedSince FactId
    | -- | 発生日のほかの内容が変わった
      RevisedSince FactId
    | -- | 承認の後に記録したか直したために、いまは範囲に入る
      FoundSince SubsequentEvent
    deriving stock (Eq, Show)


data SubsequentEventView = SubsequentEventView {
    balanceSheetDate :: Day
    , approvedOn :: Maybe Day
    -- ^ 未承認なら上限を設けない
    , knownThrough :: Maybe (Id 'KTx)
    -- ^ 一覧を作った時点（承認を記録した Tx）。未承認なら今で、後の記録によって変わる
    , subsequent :: [SubsequentEvent]
    , sinceApproval :: [SinceApproval]
    }
    deriving stock (Eq, Show)


data SubsequentEventError
    = ReportNotFound ReportId
    | NotABalanceSheet ReportId
    | -- | 承認したときの帳簿を、履歴から再現できない
      ApprovalNotReproduced ReportId
    deriving stock (Eq, Show)


{- | 承認した報告版の一覧は、承認を記録した時点の事実から作る。

後から事実を直しても一覧は変わらず、違いを 'sinceApproval' に示す。
-}
subsequentEvents
    :: [(TxHeader, [DomainEvent])]
    -> ReportId
    -> BookState
    -> Either SubsequentEventError SubsequentEventView
subsequentEvents history i state = do
    report <- maybe (Left (ReportNotFound i)) Right (Report.findReport i (bookReports state))
    if Report.finalizedKind report /= Report.BalanceSheet then Left (NotABalanceSheet i) else Right ()
    let
        closing = case Report.reportRange (Report.finalizedSpec report) of
            Report.AsOfDay day -> day
            Report.During range -> rangeEnd range
        approval = Report.approvedOn report
        within day = day > closing && maybe True (day <=) approval
        view point found since = SubsequentEventView closing approval point found since
        current = Fact.allFacts (bookFacts state)
    if isNothing approval
        then pure (view Nothing (foldMap (eventsOf within) current) [])
        else do
            approvedIn <-
                maybe (Left (ApprovalNotReproduced i)) Right $
                    listToMaybe
                        [ txId header | (header, events) <- history, ReportEvent (Report.ReportApproved r _) <- events, r == i
                        ]
            then' <- first (const (ApprovalNotReproduced i)) (asRecordedAt (AtTransaction approvedIn) history)
            let
                approved = foldMap (eventsOf within) (Fact.allFacts (bookFacts then'))
                changes fact = case findFact (Fact.factId fact) (bookFacts then') of
                    Just earlier
                        | listed ->
                            [RetractedSince (Fact.factId fact) | isRetracted fact, not (isRetracted earlier)]
                                <> [ MovedSince (Fact.factId fact) (occurredIn earlier) (occurredIn fact)
                                   | occurredIn earlier /= occurredIn fact
                                   ]
                                <> [ RevisedSince (Fact.factId fact)
                                   | occurredIn earlier == occurredIn fact
                                   , Fact.revisionContent (Fact.currentRevision earlier)
                                        /= Fact.revisionContent (Fact.currentRevision fact)
                                   ]
                    _ -> [FoundSince event | event <- eventsOf within fact, event `notElem` approved]
                    where
                        listed = Set.member (Fact.factId fact) listedFacts
                listedFacts = Set.fromList (map eventFact approved)
            pure (view (Just approvedIn) approved (foldMap changes current))
    where
        isRetracted fact = case Fact.factStatus fact of
            Fact.Retracted _ _ -> True
            _ -> False


-- | 一つの事実の、範囲に入る日付。
eventsOf :: (Day -> Bool) -> Fact.BusinessEvent -> [SubsequentEvent]
eventsOf within fact =
    [OccurredAfter (Fact.factId fact) (occurredIn fact) | within (occurredIn fact)]
        <> [KnownAfter (Fact.factId fact) known | within (knownDay known)]
    where
        known = Fact.revisionKnownOn (NonEmpty.head (Fact.factRevisions fact))
        knownDay = \case
            Declared day -> day
            DefaultedToRecordedDay day -> day


occurredIn :: Fact.BusinessEvent -> Day
occurredIn = Fact.occurredOn . Fact.dates . Fact.revisionContent . Fact.currentRevision


eventFact :: SubsequentEvent -> FactId
eventFact = \case
    OccurredAfter fact _ -> fact
    KnownAfter fact _ -> fact
