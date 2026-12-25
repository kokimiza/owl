-- | 仮想帳簿の一覧・操作の結果・正本との差分の表示（@owl sandbox@、設計書 6.24.8）。
module Interface.Presenter.Sandbox.Manage
    ( SandboxRow (..)
    , presentRows
    , presentCreated
    , presentSwitched
    )
where

import Data.Text (Text)

import Domain.Management.Tags (SandboxId)
import Domain.Shared.Id (displayId)
import Interface.Catalog.Cli.Sandbox (sandboxText)
import Interface.Catalog.Language (Language)
import Query.SandboxView (SandboxView (..), isStale)

import Interface.Catalog.Cli.Sandbox qualified as Say


-- | 一覧の一件：使っているか・ID・内容（読めなければ 'Nothing'）。
data SandboxRow = SandboxRow Bool SandboxId (Maybe SandboxView)
    deriving stock (Eq, Show)


presentRows :: Language -> [SandboxRow] -> [Text]
presentRows lang = \case
    [] -> [sandboxText lang Say.None]
    rows -> map row rows
    where
        say = sandboxText lang
        used chosen = say (if chosen then Say.InUse else Say.NotInUse)
        row (SandboxRow chosen i found) = case found of
            Nothing -> say (Say.RowUnreadable (used chosen) (displayId i))
            Just view ->
                say
                    ( (if isStale view then Say.RowStale else Say.Row)
                        (used chosen)
                        (displayId i)
                        (viewName view)
                        (displayId (viewBase view))
                        (viewRecorded view)
                    )


presentCreated :: Language -> SandboxId -> Text -> Text -> [Text]
presentCreated lang i name base =
    [ sandboxText lang (Say.Created name (displayId i) base)
    , sandboxText lang (Say.HowToSwitch (displayId i))
    ]


presentSwitched :: Language -> SandboxId -> Text -> Text
presentSwitched lang i name = sandboxText lang (Say.Switched name (displayId i))
