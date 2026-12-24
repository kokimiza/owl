-- | 課税期間の保存の運用の申告の入出力。
module Application.Port.Compliance.DeclarePractice
    ( DeclarePracticeRequest (..)
    , DeclarePracticeResponse (..)
    )
where

import Data.Text (Text)

import Domain.Preservation (SearchArrangement)


data DeclarePracticeRequest = DeclarePracticeRequest {
    dpPeriod :: Text
    , dpArrangement :: SearchArrangement
    , dpAnswers :: [(Text, Bool)]
    -- ^ 規則の前提の名前と、満たすか。答えなかった前提は、評価で要確認になる
    }
    deriving stock (Eq, Show)


-- | 申告した課税期間。
newtype DeclarePracticeResponse = DeclarePracticeResponse {responseDeclaredPeriod :: Text}
    deriving stock (Eq, Show)
