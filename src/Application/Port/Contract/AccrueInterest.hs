-- | 利息の見越し・繰延べの仕訳の候補（FR-SCH-007・設計書 6.34.4）：リクエストとレスポンス（Port）。
module Application.Port.Contract.AccrueInterest
    ( AccrueInterestRequest (..)
    , AccrueInterestResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)


data AccrueInterestRequest = AccrueInterestRequest {
    aiContract :: Text
    , aiThrough :: Day
    , aiInterestAccount :: Text
    , aiBalanceAccount :: Text
    -- ^ 未収利息・未払利息・前受利息・前払利息のうち、この契約に当たるもの
    , aiReverseOn :: Maybe Day
    , aiDescription :: Maybe Text
    }
    deriving stock (Eq, Show)


data AccrueInterestResponse = AccrueInterestResponse {
    responseAccruedContract :: Text
    , responseAccrualEntry :: Text
    }
    deriving stock (Eq, Show)
