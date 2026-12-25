-- | 確定した明細の割当の変更（FR-MGT-001）：リクエストとレスポンス（Port）。
module Application.Port.Management.RetagLine
    ( RetagLineRequest (..)
    , RetagLineResponse (..)
    )
where

import Data.Text (Text)

import Application.Port.Resolve.Input (AxisRequest, TagRequest)


-- | @rlLine@ は仕訳の明細（@JE-xxxxxxxx/n@）。
data RetagLineRequest = RetagLineRequest {
    rlLine :: Text
    , rlAssign :: [TagRequest]
    , rlClear :: [AxisRequest]
    -- ^ 未割当に戻す軸。どちらにも挙げない軸は変えない
    , rlReason :: Text
    }
    deriving stock (Eq, Show)


newtype RetagLineResponse = RetagLineResponse {responseRetaggedLine :: Text}
    deriving stock (Eq, Show)
