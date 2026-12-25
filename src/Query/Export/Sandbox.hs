{- | 仮想帳簿から書き出す文書の印（設計書 6.24.8・10.4、FR-MGT-008、MG17）。

CSV と JSON は注意書きの行を持てないので、内容そのものに仮想帳簿であること・起点・正本との差分を入れる：
CSV は最後の列（見出しにも内容を入れるので、行がなくても分かる）、JSON は @sandbox@ の欄。語は言語によらない。
-}
module Query.Export.Sandbox (markSandbox) where

import Data.Text (Text)

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Shared.Id (Id (..))
import Query.Diff (SemanticDiff (..))
import Query.Export.Document
import Query.SandboxView (SandboxView (..), isStale)


markSandbox :: SandboxView -> ExportDocument -> ExportDocument
markSandbox view document =
    document {
        documentTable = marked <$> documentTable document
        , documentJson = inJson <$> documentJson document
        }
    where
        marked table =
            ExportTable {
                tableColumns = tableColumns table <> ["sandbox"]
                , tableHeaders = tableHeaders table <> [label]
                , tableRows = map (<> [ValueText label]) (tableRows table)
                }
        label =
            T.unwords $
                [ "sandbox:" <> viewName view
                , "id:" <> uuid (viewSandbox view)
                , "base:" <> uuid (viewBase view)
                , "added-tx:" <> T.show (viewRecorded view)
                , "missing-tx:" <> T.show (length (diffMissing diff))
                , "changed-accounts:" <> T.show (length (diffBalances diff))
                ]
                    <> ["stale" | isStale view]
        inJson = \case
            ValueObject fields -> ValueObject (("sandbox", description) : fields)
            other -> ValueObject [("sandbox", description), ("content", other)]
        description =
            ValueObject
                [ ("name", ValueText (viewName view))
                , ("id", ValueText (uuid (viewSandbox view)))
                , ("base", ValueText (uuid (viewBase view)))
                , ("stale", ValueBool (isStale view))
                , ("addedTx", ValueInteger (toInteger (viewRecorded view)))
                , ("missingTx", ValueInteger (toInteger (length (diffMissing diff))))
                , ("changedAccounts", ValueInteger (toInteger (length (diffBalances diff))))
                , ("profit", maybe ValueNull profit (diffProfit diff))
                ]
        profit (book, here) = ValueObject [("book", ValueText (T.show book)), ("sandbox", ValueText (T.show here))]
        diff = viewDiff view


uuid :: Id k -> Text
uuid (Id u) = UUID.toText u
