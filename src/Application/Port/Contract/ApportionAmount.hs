-- | 前払・前受の期間配分の登録（FR-SCH-008）：リクエストとレスポンス（Port）。
module Application.Port.Contract.ApportionAmount
    ( ApportionAmountRequest (..)
    , ApportionAmountResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Domain.Contract.Apportionment (ApportionmentBasis, ApportionmentSide)
import Domain.Shared.Money (RoundingMethod)


data ApportionAmountRequest = ApportionAmountRequest {
    aaContract :: Text
    , aaSide :: ApportionmentSide
    , aaTotal :: Integer
    , aaFrom :: Day
    , aaTo :: Day
    -- ^ 対象の期間の末日（含む）
    , aaBasis :: ApportionmentBasis
    , aaRounding :: RoundingMethod
    }
    deriving stock (Eq, Show)


data ApportionAmountResponse = ApportionAmountResponse {
    responseApportionedContract :: Text
    , responseApportionment :: Int
    }
    deriving stock (Eq, Show)
