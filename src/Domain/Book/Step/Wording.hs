{- | 並行して書いた、文のある同じ内容の記録（eyrie の設計書 8.4「抹消できる値と`step`」）。

抹消できる文は中身が渡らないので、二つの記録の文が同じかを知れない。OWL が文を作る記録は、文のほかが同じなら一つにまとめる。
人が文を書く記録は、文があれば、同じ文でもまとめない。違うメモを黙って捨てないためである。
-}
module Domain.Book.Step.Wording
    ( Author (..)
    , authorOf
    )
where

import Data.Text qualified as T

import Domain.Event
import Domain.Ledger.Journal (JournalEntry, Origin (..), entryId, origin, postingKey)

import Domain.Asset qualified as Asset
import Domain.Evidence qualified as Evidence
import Domain.Ingestion qualified as Ingestion
import Domain.Ledger.Journal qualified as Journal


-- | 記録の文を書いたもの。
data Author = Owl | Person
    deriving stock (Eq, Show)


-- | @following@ は、同じ記録の中でそれに続くイベント。
authorOf :: [DomainEvent] -> DomainEvent -> Author
authorOf following = \case
    JournalEvent (Journal.JournalDrafted e) | isDraftedByOwl following e -> Owl
    IngestionEvent (Ingestion.StatementImported _ _) -> Owl
    EvidenceEvent (Evidence.DocumentFieldsExtracted _ _) -> Owl
    -- 登録で OWL が書く文は、ファイル名だけ。控えと取得元は人が書く
    EvidenceEvent (Evidence.EvidenceAcquired e)
        | all T.null (Evidence.evidenceNote e)
        , all T.null (Evidence.acquisitionSource (Evidence.artifactAcquisition (Evidence.originalArtifact e))) ->
            Owl
    _ -> Person


{- | OWL が摘要を付けた下書きか。

判断から作る仕訳は、摘要を人が書く。償却と処分だけは、OWL が作る。
-}
isDraftedByOwl :: [DomainEvent] -> JournalEntry -> Bool
isDraftedByOwl following e = case origin e of
    ReversalOf _ _ -> True
    FromRecurrence _ -> True
    ScheduledReversalOf _ -> True
    FromAllocation _ _ -> True
    FromSchedule _ _ -> True
    FromDecisions _ -> any Asset.isDepreciationKey (postingKey e) || isDisposal
    Manual _ -> False
    CorrectionOf {} -> False
    AdjustmentOf _ _ -> False
    OpeningBalance _ -> False
    where
        isDisposal =
            or
                [ Asset.disposalEntry disposal == entryId e
                | AssetEvent (Asset.AssetDisposed _ disposal) <- following
                ]
