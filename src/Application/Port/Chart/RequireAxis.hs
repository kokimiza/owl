-- | 勘定科目ごとの軸の要否（FR-MGT-001）：リクエストとレスポンス（Port）。
module Application.Port.Chart.RequireAxis
    ( RequireAxisRequest (..)
    , RequireAxisResponse (..)
    )
where

import Data.Text (Text)

import Application.Port.Resolve.Input (AxisRequest)
import Domain.Management.Tags (AxisRequirement)


data RequireAxisRequest = RequireAxisRequest {
    rxAccount :: Text
    , rxAxis :: AxisRequest
    , rxRequirement :: AxisRequirement
    , rxReason :: Text
    }
    deriving stock (Eq, Show)


newtype RequireAxisResponse = RequireAxisResponse {responseAxisAccount :: Text}
    deriving stock (Eq, Show)
