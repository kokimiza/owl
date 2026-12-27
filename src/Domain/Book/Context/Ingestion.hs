-- | 取込の判断が、ほかの集約から読む情報。
module Domain.Book.Context.Ingestion
    ( ingestionContext
    )
where

import Domain.Book.State
import Domain.Shared.Occasion (Occasion (..))
import Domain.Shared.Ref (EntityRef (..))

import Domain.Fact qualified as Fact
import Domain.Ingestion qualified as Ingestion


-- | 受け取るときは、並行して取り消された事実を指していても断らない。下書きの事実を指すものは、どの順でも生じないので断る。
ingestionContext :: Occasion -> BookState -> Ingestion.IngestionContext
ingestionContext occasion state =
    Ingestion.IngestionContext
        (bookEvidence state)
        ((`entityExists` state) . RefAccount)
        availableFact
        occasion
    where
        availableFact i = case Fact.findFact i (bookFacts state) of
            Just fact -> Fact.factStatus fact == Fact.Confirmed || (occasion == Receiving && Fact.isRetracted fact)
            Nothing -> False
