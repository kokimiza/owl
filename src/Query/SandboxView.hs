{- | 読み取りモデル：仮想帳簿（設計書 6.24.8、FR-MGT-008、MG16・MG17）。

起点・正本との差分・古くなったかを示す。仮想帳簿から出すすべての出力に、この内容を付ける。
-}
module Query.SandboxView
    ( SandboxView (..)
    , sandboxView
    , isStale
    )
where

import Control.Applicative ((<|>))
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day (ModifiedJulianDay))
import Data.Time.Clock (UTCTime)
import Data.UUID.Types (UUID)

import Domain.Book (BookState, bookLedger)
import Domain.Book.TxHistory (TxHistory)
import Domain.Ledger.JournalEntry (accountingDate, findPostedEntries)
import Domain.Management.Tags (SandboxId)
import Domain.Sandbox
import Domain.Shared.Id (Id, Kind (..))
import Query.Diff (SemanticDiff (..), compareBooks)
import Query.Log (transactionLog)


data SandboxView = SandboxView {
    viewSandbox :: SandboxId
    , viewName :: Text
    , viewBase :: Id 'KTx
    -- ^ 起点の Tx
    , viewCreatedAt :: UTCTime
    , viewTips :: [Id 'KTx]
    -- ^ 今の正本の末端
    , viewRecorded :: Int
    -- ^ 仮想帳簿だけの Tx の件数
    , viewAsOf :: Maybe Day
    -- ^ 差分を集計した会計日（正本と仮想帳簿の、最も遅い確定仕訳の日）。確定仕訳がなければ 'Nothing'
    , viewDiff :: SemanticDiff
    -- ^ 正本（A）と仮想帳簿（B）の差分。'diffMissing' は、起点が知らない正本の Tx
    }
    deriving stock (Eq, Show)


-- | 起点の後に正本が進んだか。起点だけが末端なら、正本の Tx はすべて起点の祖先である。
isStale :: SandboxView -> Bool
isStale view = viewTips view /= [viewBase view]


{- | @authors@ は Tx を書いた端末、@history@・@tips@・@canonical@ は今の正本、@simulated@ は仮想帳簿の状態。差分を集計する会計日は @asOf@、
なければ最も遅い確定仕訳の日（先の日付の試算も差分に入るように）。
-}
sandboxView
    :: Maybe Day
    -> Map (Id 'KTx) UUID
    -> TxHistory
    -> [Id 'KTx]
    -> BookState
    -> BookState
    -> SandboxBook
    -> SandboxView
sandboxView asOf authors history tips canonical simulated sandbox =
    SandboxView {
        viewSandbox = sandboxId sandbox
        , viewName = sandboxName sandbox
        , viewBase = sandboxBase sandbox
        , viewCreatedAt = sandboxCreatedAt sandbox
        , viewTips = tips
        , viewRecorded = length (sandboxTxs sandbox)
        , viewAsOf = day
        , viewDiff = compareBooks (fromMaybe (ModifiedJulianDay 0) day) entries canonical simulated
        }
    where
        day =
            asOf
                <|> maximum
                    ( Nothing
                        : map (Just . accountingDate) (concatMap (findPostedEntries . bookLedger) [canonical, simulated])
                    )
        -- 識別子で絞らない変更履歴は、並べられない Tx があるときだけ失敗する。正本も仮想帳簿も再生できているので起きない
        entries = either (const []) id (transactionLog authors Nothing (history <> sandboxTxs sandbox))
