-- | 抹消したい値が、どの記録にいつまで使われているか（設計書 9.15.3）。保存義務の評価の材料にする。
module Domain.Book.RedactionScope
    ( lastUsedOn
    , lastUsedIn
    , latestConcurrentDay
    , describedEvidence
    , declaredValues
    )
where

import Data.Foldable (toList)
import Data.List.NonEmpty (nonEmpty)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime)
import Data.Time.LocalTime (hoursToTimeZone, localDay, utcToLocalTime)
import Data.Typeable (Proxy (..), typeRep)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book.Transaction (TxHeader (..), excludedTxs, txParents)
import Domain.Book.TxHistory (TxHistory, ancestorsOf)
import Domain.Event (DomainEvent (..), latestDay, touchedRecordKinds, touchedRecords)
import Domain.Redaction (RedactedValue (..), RedactionEvent (..))
import Domain.Shared.Id (Id (..), Kind (KEvidence, KTx))


{- | その記録に関わる最も遅い日。同じ記録に触れた後の Tx も数える。
履歴に見つからなければ、今日まで使われているものとして評価する。
-}
lastUsedOn :: Day -> TxHistory -> Id 'KTx -> DomainEvent -> Day
lastUsedOn today history tx event =
    fromMaybe today (lastUsedIn [(txId h, txRecordedAt h, es) | (h, es) <- history] tx event)


-- | 宣言時も受信時も、並行する記録の再評価と同じ日付境界で照合する。
lastUsedIn :: [(Id 'KTx, UTCTime, [DomainEvent])] -> Id 'KTx -> DomainEvent -> Maybe Day
lastUsedIn history tx event =
    fmap maximum . nonEmpty $
        [ day
        | (i, at, events) <- history
        , other <- events
        , (i == tx && other == event) || not (Set.disjoint touched (touchedRecords other))
        , day <- usageDays at other
        ]
    where
        touched = touchedRecords event


usageDays :: UTCTime -> DomainEvent -> [Day]
usageDays at event = localDay (utcToLocalTime (hoursToTimeZone 14) at) : foldMap pure (latestDay event)


{- | 宣言（@declaration@）と並行する Tx のうち、同じ記録に触れたものの最も遅い日。宣言の祖先と子孫は数えない。
祖先は宣言のときに数えてあり、子孫は値が使えなくなった後の記録である。

記録した時刻の日は、世界で最も日付の早い地域の日とする。端末の時間帯で答えが変わらず、期限を短く見ることもない。
-}
latestConcurrentDay :: TxHistory -> Id 'KTx -> DomainEvent -> Maybe Day
latestConcurrentDay history declaration event =
    fmap maximum . nonEmpty $
        [ day
        | (header, events) <- history
        , txId header `Set.notMember` related
        , txId header `Set.notMember` excluded
        , other <- events
        , not (Set.disjoint touched (touchedRecords other))
        , day <- usageDays (txRecordedAt header) other
        ]
    where
        touched = touchedRecords event
        excluded = excludedTxs (map fst history)
        related = ancestorsOf history declaration <> later
        -- 履歴は親が先に並ぶ
        later = foldl' follow (Set.singleton declaration) (map fst history)
        follow found header
            | any (`Set.member` found) (txParents (txLink header)) = Set.insert (txId header) found
            | otherwise = found


-- | 証憑の記録なら、その証憑。証憑の保存義務も評価するために使う。
describedEvidence :: DomainEvent -> [Id 'KEvidence]
describedEvidence = \case
    event@(EvidenceEvent _) ->
        [ Id u | (u, kind) <- Map.toList (touchedRecordKinds event), kind == typeRep (Proxy @(Id 'KEvidence))
        ]
    _ -> []


-- | 抹消を宣言した値：宣言の対象の Tx と、値の番号（9.15.3）。
declaredValues :: Foldable f => f [DomainEvent] -> Map (Id 'KTx) (Set Int)
declaredValues records =
    Map.fromListWith
        (<>)
        [ (redactedTx value, Set.singleton (redactedSlot value))
        | events <- toList records
        , RedactionEvent (ValuesRedacted values _ _) <- events
        , value <- toList values
        ]
