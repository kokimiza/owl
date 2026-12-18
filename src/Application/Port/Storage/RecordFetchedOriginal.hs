module Application.Port.Storage.RecordFetchedOriginal (RecordFetchedOriginalRequest (..)) where

import Data.Text (Text)

import Domain.Evidence (ContentHash, EvidenceId)

import Domain.Storage qualified as S


-- | 他の端末から取得した原本の所在と検証（9.11.8）。同じ Tx で記録する。
data RecordFetchedOriginalRequest = RecordFetchedOriginalRequest {
    fetchedEvidence :: EvidenceId
    , fetchedProvider :: S.StorageInput
    , fetchedLocator :: S.SealedLocator
    , fetchedCustodian :: Text
    , fetchedExpected :: ContentHash
    , fetchedObserved :: ContentHash
    }
