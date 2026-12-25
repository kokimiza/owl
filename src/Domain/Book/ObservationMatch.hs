-- | 取り込んだ明細と、帳簿の事実の照合候補（設計書 6.5、FR-MAT-002）。取引先は、マスタの現在の名称で比べる。
module Domain.Book.ObservationMatch (findMatchCandidates) where

import Domain.Book.State

import Domain.Fact qualified as Fact
import Domain.Ingestion qualified as Ingestion
import Domain.Master.Counterparty qualified as Counterparty


-- | 下書きの事実も候補にする（確定すれば特定できる）。取り下げた事実は候補にしない。
findMatchCandidates :: BookState -> Ingestion.ObservationId -> [Ingestion.MatchCandidate]
findMatchCandidates state i =
    Ingestion.matchCandidates
        nameOf
        i
        [ (Fact.factId fact, Fact.revisionContent (Fact.currentRevision fact))
        | fact <- Fact.allFacts (bookFacts state)
        , not (Fact.isRetracted fact)
        ]
        (bookIngestion state)
    where
        nameOf party =
            Counterparty.counterpartyName . Counterparty.counterpartyContent
                <$> Counterparty.findCounterparty party (bookCounterparties state)
