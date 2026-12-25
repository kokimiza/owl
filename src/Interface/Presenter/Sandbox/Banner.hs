{- | 仮想帳簿であることの表示（設計書 6.24.8、FR-MGT-008、MG17）。仮想帳簿から出すすべての出力に付ける：
仮想帳簿であること・起点・正本との差分・古くなったか。
-}
module Interface.Presenter.Sandbox.Banner
    ( presentBanner
    , presentMark
    )
where

import Data.Foldable (toList)
import Data.Text (Text)

import Data.Text qualified as T

import Domain.Shared.Id (Id, Kind (KTx), displayId)
import Domain.Shared.IdResolution (displayIdAmong)
import Interface.Catalog.Cli.Sandbox (sandboxText)
import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Language (Language)
import Query.Diff (SemanticDiff (..))
import Query.SandboxView (SandboxView (..), isStale)

import Interface.Catalog.Cli.Sandbox qualified as Say


-- | 出力の先頭に付ける行。@known@ は帳簿の全 Tx（短縮 ID を一意にするため）。
presentBanner :: Language -> [Id 'KTx] -> SandboxView -> [Text]
presentBanner lang known view =
    [ say (Say.Banner (viewName view) (displayId (viewSandbox view)))
    , say (Say.Base (shown (viewBase view)))
    , say (Say.Recorded (viewRecorded view))
    ]
        <> [say (Say.Balances (length (diffBalances diff)) (T.show day)) | day <- toList (viewAsOf view)]
        <> [ say (Say.Profit (groupDigits inBook) (groupDigits here))
           | (inBook, here) <- toList (diffProfit diff)
           ]
        <> [ say (Say.Stale (length (diffMissing diff)) (T.unwords (map shown (viewTips view))))
           | isStale view
           ]
    where
        say = sandboxText lang
        diff = viewDiff view
        shown = displayIdAmong (viewTips view <> known)


-- | 画面の最上行に出す短い札（描くたびに作るので、残高の差分は計算しない）。
presentMark :: Language -> SandboxView -> Text
presentMark lang view =
    sandboxText
        lang
        ( (if isStale view then Say.MarkStale else Say.Mark)
            (viewName view)
            (displayId (viewBase view))
            (viewRecorded view)
        )
