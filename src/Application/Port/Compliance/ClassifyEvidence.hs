-- | 証憑の法令上の保存区分の記録の入出力。
module Application.Port.Compliance.ClassifyEvidence
    ( ClassifyEvidenceRequest (..)
    , ClassifyEvidenceResponse (..)
    )
where

import Data.Text (Text)

import Domain.Preservation (PreservationProfile)


data ClassifyEvidenceRequest = ClassifyEvidenceRequest {
    ceEvidence :: Text
    , ceProfile :: PreservationProfile
    , ceReason :: Text
    }
    deriving stock (Eq, Show)


-- | 分類した証憑の短縮 ID。
newtype ClassifyEvidenceResponse = ClassifyEvidenceResponse {responseClassified :: Text}
    deriving stock (Eq, Show)
