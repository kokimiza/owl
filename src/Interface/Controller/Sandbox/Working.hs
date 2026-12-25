{- | 使っている帳簿（正本か仮想帳簿）での実行（設計書 6.24.8、FR-MGT-008）。

仮想帳簿に切り替えている間の出力には、必ず仮想帳簿であること・起点・正本との差分を付ける（MG17）。正本でだけ使える
コマンドは、黙って正本に対して実行せずに断る。
-}
module Interface.Controller.Sandbox.Working
    ( framed
    , bannerOf
    , markedAs
    , onBookOnly
    )
where

import Data.Text (Text)

import Domain.Book (bookTransactionIds)
import Domain.Shared.Id (displayId)
import Infrastructure.OpenBook
import Interface.Catalog.Cli.Sandbox (SandboxText (CommandNeedsBook, LeaveHint), sandboxText)
import Interface.Catalog.Language (Language)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Failure (plainLabels, presentFailure)
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Interface.Presenter.Sandbox.Banner (presentBanner)
import Query.Export (ExportDocument)
import Query.Export.Sandbox (markSandbox)


-- | 仮想帳簿なら、結果の先頭にその表示を付ける。記録した後の差分を示すよう、終わってから開き直して作る。
framed :: Language -> OpenBook -> IO Outcome -> IO Outcome
framed lang book action = do
    outcome <- action
    case openedSource book of
        Canonical -> pure outcome
        InSandbox _ -> do
            latest <- either (const book) id <$> reopenBook book
            pure (under (bannerOf lang latest) outcome)
    where
        under banner (Outcome (Notice tone body) code) = Outcome (Notice tone (banner <> body)) code


-- | 仮想帳簿の表示（正本なら空）。書き出すファイルの先頭にも使う。
bannerOf :: Language -> OpenBook -> [Text]
bannerOf lang book =
    foldMap (presentBanner lang (bookTransactionIds (openedState book))) (openedSandboxView book)


-- | 書き出す文書の中身に、仮想帳簿の印を付ける（正本なら変えない）。注意書きを持てない形式でも、ファイルだけで見分けられる。
markedAs :: OpenBook -> ExportDocument -> ExportDocument
markedAs book = maybe id markSandbox (openedSandboxView book)


-- | 正本でだけ使えるコマンドを実行する。仮想帳簿を使っていれば、実行せずに断る。
onBookOnly :: Language -> FilePath -> IO (Either Outcome a) -> IO (Either Outcome a)
onBookOnly lang root action =
    openedSelection root >>= \case
        Left e -> pure (Left (Outcome (presentFailure lang plainLabels (NotSaved e)) 4))
        Right (Just i) ->
            pure . Left $
                Outcome
                    (Notice Failed [sandboxText lang (CommandNeedsBook (displayId i)), sandboxText lang LeaveHint])
                    1
        Right Nothing -> action
