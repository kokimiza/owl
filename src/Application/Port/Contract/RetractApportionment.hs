-- | 誤って記録した期間配分の取消（FR-SCH-008）：リクエストとレスポンス（Port）。
module Application.Port.Contract.RetractApportionment
    ( RetractApportionmentRequest (..)
    , RetractApportionmentResponse (..)
    )
where

import Data.Text (Text)


data RetractApportionmentRequest = RetractApportionmentRequest {
    raContract :: Text
    , raNumber :: Int
    , raReason :: Text
    }
    deriving stock (Eq, Show)


data RetractApportionmentResponse = RetractApportionmentResponse {
    responseRetractedContract :: Text
    , responseRetractedApportionment :: Int
    }
    deriving stock (Eq, Show)
