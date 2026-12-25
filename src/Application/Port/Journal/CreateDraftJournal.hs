-- | 手入力の仕訳下書きの作成（FR-JNL-001, FR-JNL-002）：リクエストとレスポンス（Port）。
module Application.Port.Journal.CreateDraftJournal
    ( CreateDraftJournalRequest (..)
    , CreateDraftJournalResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Application.Port.Resolve.Input (LineRequest, ReverseOnRequest)
import Domain.Ledger.Journal (EntryKind)


data CreateDraftJournalRequest = CreateDraftJournalRequest {
    cjKind :: EntryKind
    , cjDate :: Day
    , cjDescription :: Text
    , cjLines :: [LineRequest]
    , cjReason :: Text
    -- ^ 会計判断を経ずに手入力する理由（由来として残る）
    , cjReverseOn :: Maybe ReverseOnRequest
    -- ^ 見越・繰延を取り崩す日（FR-MGT-004）
    }
    deriving stock (Eq, Show)


newtype CreateDraftJournalResponse = CreateDraftJournalResponse {responseDraftEntry :: Text}
    deriving stock (Eq, Show)
