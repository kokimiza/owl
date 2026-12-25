-- | 抹消したい値が、どの記録にいつまで使われているか（設計書 9.15.3）。保存義務の評価の材料にする。
module Domain.Book.RedactionScope
    ( lastUsedOn
    , describedEvidence
    )
where

import Data.List.NonEmpty (nonEmpty)
import Data.Time.Calendar (Day)
import Data.Time.LocalTime (TimeZone, localDay, utcToLocalTime)
import Data.Typeable (Proxy (..), typeRep)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book.Transaction (TxHeader (..))
import Domain.Book.TxHistory (TxHistory)
import Domain.Event (DomainEvent (..), latestDay, touchedRecordKinds, touchedRecords)
import Domain.Shared.Id (Id (..), Kind (KEvidence, KTx))


{- | その記録に関わる最も遅い日。同じ記録に触れた後の Tx も数える。
履歴に見つからなければ、今日まで使われているものとして評価する。
-}
lastUsedOn :: TimeZone -> Day -> TxHistory -> Id 'KTx -> DomainEvent -> Day
lastUsedOn zone today history tx event =
    maybe today maximum . nonEmpty $
        [ day
        | (header, events) <- history
        , other <- events
        , (txId header == tx && other == event) || not (Set.disjoint touched (touchedRecords other))
        , day <- localDay (utcToLocalTime zone (txRecordedAt header)) : foldMap pure (latestDay other)
        ]
    where
        touched = touchedRecords event


-- | 証憑の記録なら、その証憑。証憑の保存義務も評価するために使う。
describedEvidence :: DomainEvent -> [Id 'KEvidence]
describedEvidence = \case
    event@(EvidenceEvent _) ->
        [ Id u | (u, kind) <- Map.toList (touchedRecordKinds event), kind == typeRep (Proxy @(Id 'KEvidence))
        ]
    _ -> []
