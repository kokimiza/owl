{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | 取込の一回分と、その対象の期間・件数。
module Domain.Ingestion.Batch
    ( Coverage (..)
    , ImportResult (..)
    , ImportBatch (..)
    , importId
    , batchSource
    , batchProfile
    , batchAccount
    , batchCoverage
    , batchResult
    , batchHeaders
    , batchHash
    , importErrors
    , inferredCoverage
    )
where

import Data.Data (Data)
import Data.Text (Text)
import GHC.Generics (Generic)

import Domain.Book.Account (AccountId)
import Domain.Ingestion.Observation
import Domain.Ingestion.Profile
import Domain.Ingestion.Row
import Domain.Shared.DateRange (DateRange, mkDateRange)
import Domain.Shared.Digest (ContentHash)

import Domain.Evidence qualified as Evidence


data Coverage = DeclaredCoverage DateRange | InferredCoverage DateRange
    deriving stock (Data, Eq, Generic, Show)


data ImportResult = ImportResult Int Int Int Int Int [RowError]
    deriving stock (Data, Eq, Generic, Show)


data ImportBatch
    = -- | 最後は、ファイルの見出し。行の読み取りを、記録だけからやり直せるようにする
      ImportBatch
        ImportId
        Evidence.EvidenceId
        ContentHash
        ProfileRef
        ProfileInput
        AccountId
        (Maybe Coverage)
        ImportResult
        [Text]
    deriving stock (Data, Eq, Generic, Show)


importId :: ImportBatch -> ImportId
importId (ImportBatch i _ _ _ _ _ _ _ _) = i


batchSource :: ImportBatch -> Evidence.EvidenceId
batchSource (ImportBatch _ e _ _ _ _ _ _ _) = e


batchProfile :: ImportBatch -> ProfileRef
batchProfile (ImportBatch _ _ _ ref _ _ _ _ _) = ref


batchAccount :: ImportBatch -> AccountId
batchAccount (ImportBatch _ _ _ _ _ account _ _ _) = account


batchCoverage :: ImportBatch -> Maybe Coverage
batchCoverage (ImportBatch _ _ _ _ _ _ coverage _ _) = coverage


batchResult :: ImportBatch -> ImportResult
batchResult (ImportBatch _ _ _ _ _ _ _ result _) = result


batchHash :: ImportBatch -> ContentHash
batchHash (ImportBatch _ _ hash _ _ _ _ _ _) = hash


importErrors :: ImportResult -> [RowError]
importErrors (ImportResult _ _ _ _ _ errors) = errors


-- | ファイルの見出しのうち、取込プロファイルが列の名前で指すもの。ほかの欄は空。
batchHeaders :: ImportBatch -> [Text]
batchHeaders (ImportBatch _ _ _ _ _ _ _ _ headers) = headers


inferredCoverage :: [Observation] -> Maybe Coverage
inferredCoverage imported = case map (rowDate . observationNormalized) imported of
    [] -> Nothing
    date : dates ->
        let
            (start, end) = foldl' (\(low, high) current -> (min low current, max high current)) (date, date) dates
        in
            InferredCoverage <$> mkDateRange start end
