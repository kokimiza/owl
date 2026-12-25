-- | 定期取引の登録（FR-MGT-003）：リクエストとレスポンス（Port）。
module Application.Port.Management.RegisterRecurring
    ( RegisterRecurringRequest (..)
    , RegisterRecurringResponse (..)
    )
where

import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Application.Port.Resolve.Input (TemplateLineRequest)
import Domain.Management (Schedule)


data RegisterRecurringRequest = RegisterRecurringRequest {
    rrDescription :: Text
    , rrPattern :: Either Text (NonEmpty TemplateLineRequest)
    -- ^ 仕訳辞書か、明細の型
    , rrSchedule :: Schedule
    , rrAmounts :: [(Int, Integer)]
    -- ^ 最初の日からの、明細の番号ごとの金額（円）
    , rrFrom :: Day
    , rrTo :: Maybe Day
    , rrContract :: Maybe Text
    -- ^ この取引が払う契約
    }
    deriving stock (Eq, Show)


newtype RegisterRecurringResponse = RegisterRecurringResponse {responseRecurring :: Text}
    deriving stock (Eq, Show)
