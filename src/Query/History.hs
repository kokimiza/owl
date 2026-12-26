-- | 記録時点の帳簿と、申告された認識時点の経済的事実（FR-HIS-013, FR-HIS-014）。
module Query.History
    ( RecordedAt (..)
    , HistoryError (..)
    , asRecordedAt
    , historyAt
    , isChain
    , KnownFact (..)
    , knowledgeAt
    )
where

import Control.Monad ((<=<))
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book
import Domain.Event (DomainEvent)
import Domain.Shared.Id
import Domain.Shared.Reason (Reason)

import Domain.Assessment qualified as A
import Domain.Fact qualified as Fact


data RecordedAt = AtTransaction (Id 'KTx) | AtTime UTCTime
    deriving stock (Eq, Show)


data HistoryError
    = UnknownTransaction (Id 'KTx)
    | InvalidLineage [LineageError]
    | InvalidTransaction TransactionError
    deriving stock (Eq, Show)


asRecordedAt :: RecordedAt -> [(TxHeader, [DomainEvent])] -> Either HistoryError BookState
asRecordedAt point = first InvalidTransaction . replayHistory <=< historyAt point


-- | その時点までの Tx（指定した Tx とその祖先、または時刻までに記録したもの）。親が先。
historyAt
    :: RecordedAt -> [(TxHeader, [DomainEvent])] -> Either HistoryError [(TxHeader, [DomainEvent])]
historyAt (AtTime _) [] = Right []
historyAt point history = do
    selected <- case point of
        AtTransaction target | Map.notMember target events -> Left (UnknownTransaction target)
        _ -> do
            ordered <- lineageOrder <$> first InvalidLineage (linearize (map fst history))
            pure $ case point of
                AtTransaction target -> foldr includeAncestors (Set.singleton target) ordered
                AtTime cutoff -> foldl' (includeRecorded cutoff) Set.empty ordered
    lineage <- case [h | (h, _) <- history, Set.member (txId h) selected] of
        [] -> Right []
        headers -> lineageOrder <$> first InvalidLineage (linearize headers)
    pure [(h, Map.findWithDefault [] (txId h) events) | h <- lineage]
    where
        events = Map.fromList [(txId h, es) | (h, es) <- history]
        includeAncestors h ids
            | Set.member (txId h) ids = foldr Set.insert ids (txParents (txLink h))
            | otherwise = ids
        includeRecorded cutoff ids h
            | txRecordedAt h <= cutoff && all (`Set.member` ids) (txParents (txLink h)) =
                Set.insert (txId h) ids
            | otherwise = ids


{- | 最初の Tx から一つずつ続くだけの並びか。そうなら、並べ直しても同じで、除外もない（'linearize' を省く）。
ID の重なりも確かめる。
-}
isChain :: [TxHeader] -> Bool
isChain headers =
    map txLink headers == zipWith const (Genesis : map (Follows . txId) headers) headers
        && Set.size (Set.fromList (map txId headers)) == length headers


data KnownFact
    = KnownRevision Fact.FactId Fact.Revision
    | KnownRetraction Fact.FactId Reason Fact.KnownOn
    | KnownErrorAssessment (Id 'KAssessment) Fact.KnownOn
    deriving stock (Eq, Show)


knowledgeAt :: Day -> BookState -> [KnownFact]
knowledgeAt date state =
    concatMap known (Fact.allFacts (bookFacts state))
        <> [ KnownErrorAssessment (A.assessmentId a) whenKnown
           | a <- A.allAssessments (bookAssessments state)
           , A.ErrorContent _ whenKnown _ _ _ _ _ <- [A.assessmentContent a]
           , knownBy whenKnown
           ]
    where
        known fact =
            [ KnownRevision (Fact.factId fact) rev
            | rev <- toList (Fact.factRevisions fact)
            , knownBy (Fact.revisionKnownOn rev)
            ]
                <> case Fact.factStatus fact of
                    Fact.Retracted why whenKnown | knownBy whenKnown -> [KnownRetraction (Fact.factId fact) why whenKnown]
                    _ -> []
        knownBy (Fact.Declared day) = day <= date
        knownBy (Fact.DefaultedToRecordedDay day) = day <= date
