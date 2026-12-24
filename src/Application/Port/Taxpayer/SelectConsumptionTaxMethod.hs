-- | 課税期間の消費税の計算方式の選択（FR-TXP-003）：リクエストとレスポンス（Port）。
module Application.Port.Taxpayer.SelectConsumptionTaxMethod
    ( SelectConsumptionTaxMethodRequest (..)
    , SelectConsumptionTaxMethodResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Domain.Taxpayer (ConsumptionTaxMethod, MethodEligibility)


data SelectConsumptionTaxMethodRequest = SelectConsumptionTaxMethodRequest {
    smPeriod :: Text
    , smMethod :: ConsumptionTaxMethod
    , smAnswers :: [(Text, Bool)]
    -- ^ 規則の前提への回答（前提の名前と、満たすか）
    , smAppliedOn :: Maybe Day
    -- ^ 届出書等を出した日
    , smElection :: Maybe Text
    -- ^ 届出書等の証憑
    }
    deriving stock (Eq, Show)


-- | 選んだ課税期間と、規則による評価（版・出典は評価の中の規則の参照が持つ）。
data SelectConsumptionTaxMethodResponse = SelectConsumptionTaxMethodResponse {
    responseMethodPeriod :: Text
    , responseEligibility :: Maybe MethodEligibility
    -- ^ 記録した評価（記録が読めないときだけ 'Nothing'）
    }
    deriving stock (Eq, Show)
