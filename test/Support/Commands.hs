-- | コマンドの引数を、起動と同じ解析を通して実際の帳簿で実行する（端末・資格情報ストア・プロセスは使わない）。
module Support.Commands
    ( withCommands
    , withCommandsIn
    , said
    , firstWord
    , wordsWith
    )
where

import Data.Text (Text)
import System.Directory (createDirectory)
import System.FilePath ((</>))

import Data.Text qualified as T

import Application.Command.Book.CreateBook (createBook)
import Application.Port.Book.CreateBook (CreateBookRequest)
import Domain.Shared.Actor (declaredUser)
import Infrastructure.OpenBook
import Interface.Catalog.Language (Language (..))
import Interface.Cli (Invocation (..), parseCommand)
import Interface.Controller.Book.Listing (runListing)
import Interface.Controller.Book.Operate (runOperation)
import Interface.Controller.Book.Status (runStatus)
import Interface.Controller.Contract.Manage (runContracts)
import Interface.Controller.Deadline.Manage (runDeadlines)
import Interface.Controller.Evidence.Originals (runOriginals)
import Interface.Controller.Export.Export (runExport)
import Interface.Controller.History.Manage (runHistory)
import Interface.Controller.History.RedactValues (runRedaction)
import Interface.Controller.Sandbox.Manage (runSandbox)
import Interface.Controller.Traceability.Explain (runExplain)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Notice (Notice (..))
import Support.AppFixtures (createRequest)
import Support.Store (memoryKeyStore, testPeer)
import Support.TempDir (withTempDir)


withCommands :: (FilePath -> ([String] -> IO Outcome) -> IO a) -> IO a
withCommands = withCommandsIn createRequest


-- | 帳簿を作り、そのフォルダと、引数を実行する関数（@--book@ は添える）を渡す。
withCommandsIn :: CreateBookRequest -> (FilePath -> ([String] -> IO Outcome) -> IO a) -> IO a
withCommandsIn request body = withTempDir \dir -> do
    let
        root = dir </> "book"
    createDirectory root
    keys <- memoryKeyStore
    blank <- openBook keys testPeer (declaredUser "owner") root >>= either (fail . show) pure
    code <- newRecoveryCode
    initial <- prepareBook blank code >>= either (fail . show) pure
    _ <- runUseCase initial (\env st -> createBook env st request) >>= either (fail . show) pure
    body root (run keys root)
    where
        run keys root args = case parseCommand (args <> ["--book", root]) of
            Right (subject, Operate book operation) -> runOperation English subject keys testPeer book operation
            Right (_, ReadBook book wanted) -> runListing English keys testPeer book wanted
            Right (_, StatusBook book period) -> runStatus English keys testPeer book period
            Right (_, ExplainBook book action) -> runExplain English keys testPeer book action
            Right (subject, Contracts book action) -> runContracts English subject keys testPeer book action
            Right (subject, Deadlines book action) -> runDeadlines English subject keys testPeer book action
            Right (subject, HistoryBook book action) -> runHistory English subject keys testPeer book action
            Right (subject, RedactBook book action) -> runRedaction English subject keys testPeer book action
            Right (subject, Originals book disk action) -> runOriginals English subject "" keys testPeer book disk action
            Right (_, Sandboxes book action) -> runSandbox English keys testPeer book action
            Right (_, ExportBook book action) -> runExport English keys testPeer book action
            other -> fail ("not a command these tests run: " <> show other)


-- | 結果の文言（行を改行でつなぐ）。
said :: Outcome -> Text
said = T.unlines . noticeLines . outcomeNotice


-- | 結果の文言に現れる、接頭辞を持つ短縮 ID。
wordsWith :: String -> Outcome -> [String]
wordsWith prefix outcome =
    [ T.unpack bare
    | w <- T.words (said outcome)
    , let
        bare = T.dropAround (`elem` punctuation) w
    , T.isPrefixOf (T.pack prefix) bare
    ]
    where
        punctuation = ",.:()（）、。" :: String


-- | 結果の文言に最初に現れる、接頭辞を持つ短縮 ID。
firstWord :: String -> Outcome -> IO String
firstWord prefix outcome = case wordsWith prefix outcome of
    w : _ -> pure w
    [] -> fail ("no " <> prefix <> " in " <> show outcome)
