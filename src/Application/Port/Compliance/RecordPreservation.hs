-- | 実施した保存措置の記録の入出力。
module Application.Port.Compliance.RecordPreservation
    ( TamperRequest (..)
    , RecordPreservationRequest (..)
    , RecordPreservationResponse (..)
    )
where

import Data.Text (Text)

import Domain.Preservation (TamperMeasure)


{- | 措置。規程による措置だけは、規程の証憑を参照する。
措置として記録したことは、要件を満たしたことを意味しない（評価は別に行う）。
-}
data TamperRequest
    = Applied TamperMeasure
    | ByRegulation Text
    deriving stock (Eq, Show)


data RecordPreservationRequest = RecordPreservationRequest {
    rpEvidence :: Text
    , rpObligation :: Maybe Text
    , rpMeasure :: TamperRequest
    , rpDetail :: Text
    -- ^ 実施した内容
    }
    deriving stock (Eq, Show)


-- | 措置を記録した証憑の短縮 ID。
newtype RecordPreservationResponse = RecordPreservationResponse {responsePreserved :: Text}
    deriving stock (Eq, Show)
