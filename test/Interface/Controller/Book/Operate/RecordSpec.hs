-- | 取引・仕訳・証憑の操作のコマンド（設計書 11.2・11.6）のテスト。
module Interface.Controller.Book.Operate.RecordSpec (spec) where

import Test.Hspec

import Data.Text qualified as T

import Domain.Book (bookAssets)
import Domain.Shared.Actor (declaredUser)
import Infrastructure.OpenBook
import Interface.Catalog.Language (Language (..))
import Interface.Cli (Invocation (..), parseInvocation, usualSubject)
import Interface.Controller.Book.Operate (runOperation)
import Interface.Controller.Book.Operate.Fixture
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Support.Store (testKeys, testPeer)
import Support.TempDir (withTempDir)

import Domain.Asset qualified as Asset


spec :: Spec
spec = describe "11.2 11.6 記録の操作のコマンド" $ do
    it "7.1 FR-JNL-001 owl add records and posts a transaction, and owl reverse reverses it" $
        withBook \_ run -> do
            added <- run purchase
            (outcomeExit added, outcomeNotice added) `shouldSatisfy` ((== 0) . fst)
            noticeTone (outcomeNotice added) `shouldBe` Succeeded
            entry <- case entriesIn added of
                e : _ -> pure e
                [] -> fail ("no journal entry in " <> show added)
            reversed <- run ["reverse", entry, "--date", "2027-02-20", "--reason", "金額の誤り"]
            outcomeExit reversed `shouldBe` 0
            -- 同じ仕訳は二度取り消せない（業務上の拒否は終了コード 1）
            again <- run ["reverse", entry, "--date", "2027-02-21", "--reason", "重ねて"]
            (outcomeExit again, noticeTone (outcomeNotice again)) `shouldBe` (1, Failed)

    it "UX-012 11.6 reports an unreadable field with the option name and exit code 2, recording nothing" $
        withBook \_ run -> do
            refused <- run (take 10 purchase <> ["--treatment", "存在しない処理", "--reason", "x"])
            outcomeExit refused `shouldBe` 2
            T.unwords (noticeLines (outcomeNotice refused)) `shouldSatisfy` T.isInfixOf (T.pack "--treatment")

    it "FR-JNL-007 builds a draft with owl journal new and posts it with owl post" $
        withBook \_ run -> do
            drafted <-
                run
                    [ "journal"
                    , "new"
                    , "--date"
                    , "2027-03-01"
                    , "--desc"
                    , "振替"
                    , "--line"
                    , "1111:dr:500"
                    , "--line"
                    , "2012:cr:500"
                    , "--reason"
                    , "手入力"
                    ]
            outcomeExit drafted `shouldBe` 0
            entry <- case entriesIn drafted of
                e : _ -> pure e
                [] -> fail ("no draft in " <> show drafted)
            posted <- run ["post", entry]
            outcomeExit posted `shouldBe` 0
            (outcomeExit <$> run ["post", entry]) `shouldReturn` 1

    it "FR-AST-001 registers an asset" $
        withBook \root run -> do
            registered <- run ["asset", "register", "複合機", "--acquired", "2027-02-10"]
            outcomeExit registered `shouldBe` 0
            book <- openBook testKeys testPeer (declaredUser "owner") root >>= either (fail . show) pure
            length (Asset.allResources (bookAssets (openedState book))) `shouldBe` 1

    it "11.6 an operation on a folder without a book ends with exit code 4" $
        withTempDir \dir -> case parseInvocation ["post", "JE-00000000", "--book", dir] of
            Right (Operate book operation) -> do
                outcome <- runOperation English usualSubject testKeys testPeer book operation
                outcomeExit outcome `shouldBe` 4
            other -> expectationFailure (show other)

    it
        "FR-JNL-001 owl post --all-valid posts the drafts that can be posted and leaves the rest as drafts"
        $ withBook \root run -> do
            let
                draft on debit credit =
                    run
                        [ "journal"
                        , "new"
                        , "--date"
                        , on
                        , "--desc"
                        , "振替 " <> on
                        , "--line"
                        , "1011:dr:" <> debit
                        , "--line"
                        , "1012:cr:" <> credit
                        , "--reason"
                        , "手入力"
                        ]
            created <-
                traverse
                    (\(on, d, c) -> draft on d c)
                    [("2027-03-01", "500", "500"), ("2027-03-02", "700", "600"), ("2027-04-01", "300", "300")]
            map outcomeExit created `shouldBe` [0, 0, 0]
            march <- run ["post", "--all-valid", "--period", "2027-03"]
            outcomeExit march `shouldBe` 0
            draftsLeft root `shouldReturn` 2
            rest <- run ["post", "--all-valid"]
            outcomeExit rest `shouldBe` 0
            draftsLeft root `shouldReturn` 1
            -- 確定できる下書きがなければ記録せず、終了コード 1
            (outcomeExit <$> run ["post", "--all-valid"]) `shouldReturn` 1
