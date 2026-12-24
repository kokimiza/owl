-- | 法定保存の評価の作り直しの入出力。
module Application.Port.Compliance.ReassessCompliance
    ( ReassessComplianceRequest (..)
    , ReassessComplianceResponse (..)
    )
where

import Data.Text (Text)

import Domain.Preservation (ComplianceResult)


-- | 評価する証憑。省けば、適合と確かめられていない電子取引データのすべて。
newtype ReassessComplianceRequest = ReassessComplianceRequest {reassessEvidence :: Maybe Text}
    deriving stock (Eq, Show)


-- | 評価した証憑の短縮 ID と結果。
newtype ReassessComplianceResponse = ReassessComplianceResponse {responseReassessed :: [(Text, ComplianceResult)]}
    deriving stock (Eq, Show)
