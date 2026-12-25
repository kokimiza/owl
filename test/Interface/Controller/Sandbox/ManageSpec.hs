-- | 仮想帳簿のコマンドと、仮想帳簿から出すすべての出力の表示（設計書 6.24.8・11.2、FR-MGT-008、MG16・MG17）。
module Interface.Controller.Sandbox.ManageSpec (spec) where

import Data.Foldable (for_)
import Data.Text (Text)
import System.FilePath (takeDirectory, (</>))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Interface.Presenter.Book.Maintenance (Outcome (..))
import Support.Commands


type Run = [String] -> IO Outcome


must :: Run -> [String] -> IO Outcome
must run args = do
    outcome <- run args
    (args, outcomeExit outcome, said outcome) `shouldSatisfy` \(_, code, _) -> code == 0
    pure outcome


refused :: Run -> [String] -> [Text] -> Expectation
refused run args parts = do
    outcome <- run args
    (args, outcomeExit outcome) `shouldSatisfy` (/= 0) . snd
    contains outcome parts


contains, lacks :: Outcome -> [Text] -> Expectation
contains outcome parts = for_ parts \part -> said outcome `shouldSatisfy` T.isInfixOf part
lacks outcome parts = for_ parts \part -> said outcome `shouldNotSatisfy` T.isInfixOf part


expense :: String -> [String]
expense amount =
    ["journal", "new", "--date", "2027-02-15", "--desc", "消耗品", "--line", "5110:dr:" <> amount]
        <> ["--line", "1011:cr:" <> amount, "--reason", "手入力"]


-- | 仕訳を一件転記する。
posted :: Run -> String -> IO ()
posted run amount = do
    entry <- must run (expense amount) >>= firstWord "JE-"
    () <$ must run ["post", entry]


-- | 1,000 の費用がある正本から仮想帳簿を作り、切り替える。
simulated :: Run -> IO String
simulated run = do
    posted run "1000"
    i <- must run ["sandbox", "new", "試算"] >>= firstWord "SBX-"
    i <$ must run ["sandbox", "switch", i]


banner :: Text
banner = "SANDBOX 試算 ("


spec :: Spec
spec = describe "owl sandbox（6.24.8）" do
    it "FR-MGT-008 作るだけでは切り替えず、切り替えた間の記録は正本に入らない" $ withCommands \_ run -> do
        posted run "1000"
        created <- must run ["sandbox", "new", "試算"]
        lacks created [banner]
        must run ["status"] >>= (`lacks` [banner])
        i <- firstWord "SBX-" created
        must run ["sandbox", "switch", i] >>= (`contains` [banner])
        posted run "250"
        must run ["sandbox", "diff"]
            >>= (`contains` [banner, "Starts from: TX-", "2 Tx recorded only here", "1,000", "1,250"])
        must run ["sandbox", "leave"] >>= (`contains` ["Now using the book."])
        must run ["status"] >>= (`lacks` [banner])
        must run ["sandbox", "list"] >>= (`contains` ["-", T.pack i, "試算", "2 Tx"])
        must run ["sandbox", "diff", i] >>= (`contains` [banner, "1,250"])
    it "MG17 仮想帳簿を使っている間は、読むコマンドも記録するコマンドも、仮想帳簿であることを先頭に示す" $
        withCommands \_ run -> do
            _ <- simulated run
            for_
                [ ["status"]
                , ["log"]
                , ["review"]
                , ["account", "list"]
                , ["deadlines"]
                , ["contract", "list"]
                , ["dim", "list"]
                , expense "10"
                ]
                \args -> do
                    outcome <- run args
                    case T.lines (said outcome) of
                        first' : _ -> (args, first') `shouldSatisfy` T.isInfixOf banner . snd
                        [] -> expectationFailure ("no output: " <> show args)
    it "MG17 断られたときも、どの帳簿で断られたのかを示す" $ withCommands \_ run -> do
        _ <- simulated run
        refused run ["post", "JE-ffffffff"] [banner]
    it "MG17 正本でだけ使えるコマンドは、仮想帳簿を使っている間は実行しない" $ withCommands \_ run -> do
        i <- simulated run
        refused run ["redact", "JE-ffffffff"] [T.pack i, "owl sandbox leave"]
    it "MG17 FR-EXP-006 書き出したファイルだけを見ても、仮想帳簿の出力だと分かる" $ withCommands \root run -> do
        _ <- simulated run
        for_
            [ (["export", "journal", "--format", "csv"], "csv")
            , (["export", "journal", "--format", "json"], "json")
            , (["export", "beancount"], "beancount")
            , (["export", "hledger"], "journal")
            ]
            \(export, extension) -> do
                let
                    out = takeDirectory root </> ("out." <> extension)
                _ <- must run (export <> ["--out", out])
                content <- TE.decodeUtf8 <$> BS.readFile out
                (export, T.take 4000 content) `shouldSatisfy` T.isInfixOf "試算" . snd
                (export, T.toLower (T.take 4000 content)) `shouldSatisfy` T.isInfixOf "sandbox" . snd
        _ <- must run ["sandbox", "leave"]
        let
            out = takeDirectory root </> "canonical.csv"
        _ <- must run ["export", "journal", "--format", "csv", "--out", out]
        content <- TE.decodeUtf8 <$> BS.readFile out
        T.toLower content `shouldNotSatisfy` T.isInfixOf "sandbox"
    it "MG17 正本が進むと古いと示す" $ withCommands \_ run -> do
        i <- simulated run
        must run ["status"] >>= (`lacks` ["Stale"])
        _ <- must run ["sandbox", "leave"]
        posted run "30"
        must run ["sandbox", "list"] >>= (`contains` ["stale"])
        must run ["sandbox", "switch", i] >>= (`contains` ["Stale", "the book has 2 Tx"])
    it "FR-MGT-008 過去の Tx とラベルを起点にできる。時刻は起点にできない" $ withCommands \_ run -> do
        posted run "1000"
        tx <- must run ["log"] >>= firstWord "TX-"
        posted run "500"
        _ <- must run ["sandbox", "new", "過去", "--from", tx]
        must run ["sandbox", "switch", "過去"] >>= (`contains` ["Starts from: " <> T.pack tx, "Stale"])
        _ <- must run ["sandbox", "leave"]
        refused run ["sandbox", "new", "時刻", "--from", "@2027-02-15"] ["not a Tx"]
        refused run ["sandbox", "new", "ない", "--from", "TX-ffffffff"] []
        must run ["sandbox", "list"] >>= (`lacks` ["時刻", "ない"])
    it "FR-MGT-008 名前が重なれば選ばずに断り、ない仮想帳簿も断る" $ withCommands \_ run -> do
        _ <- must run ["sandbox", "new", "同じ"]
        _ <- must run ["sandbox", "new", "同じ"]
        refused run ["sandbox", "switch", "同じ"] ["several"]
        refused run ["sandbox", "discard", "同じ"] ["several"]
        refused run ["sandbox", "switch", "無名"] ["No sandbox matches"]
        refused run ["sandbox", "new", " "] ["E-MGT-042"]
    it "FR-MGT-008 使っている仮想帳簿を破棄すると正本に戻る" $ withCommands \_ run -> do
        i <- simulated run
        _ <- must run ["sandbox", "discard", i]
        must run ["status"] >>= (`lacks` [banner])
        must run ["sandbox", "list"] >>= (`contains` ["There are no sandboxes"])
        must run ["sandbox", "leave"] >>= (`contains` ["Already using the book."])
