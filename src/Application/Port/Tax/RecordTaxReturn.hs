-- | 提出した申告の記録（FR-AMD-001・002・004）：リクエストとレスポンス（Port）。
module Application.Port.Tax.RecordTaxReturn
    ( RecordTaxReturnRequest (..)
    , AmendsRequest (..)
    , RecordTaxReturnResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Domain.TaxReturn (FiledTax)


data RecordTaxReturnRequest = RecordTaxReturnRequest {
    rrPeriod :: Text
    , rrTax :: FiledTax
    , rrFiledOn :: Day
    , rrReport :: Maybe Text
    -- ^ 基礎にした報告（@RPT-xxxxxxxx@）
    , rrAmends :: Maybe AmendsRequest
    -- ^ 最初の申告ならない
    }
    deriving stock (Eq, Show)


-- | 訂正した元の申告と、その理由。
data AmendsRequest = AmendsRequest {
    amOriginal :: Text
    , amByAuthority :: Bool
    -- ^ 税務当局による更正・決定か（でなければ、訂正申告・修正申告・更正の請求）
    , amReason :: Text
    }
    deriving stock (Eq, Show)


newtype RecordTaxReturnResponse = RecordTaxReturnResponse {responseTaxReturn :: Text}
    deriving stock (Eq, Show)
