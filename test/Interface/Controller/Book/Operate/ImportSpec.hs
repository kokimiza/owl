-- | 取込のコマンド（設計書 11.2）のテスト。
module Interface.Controller.Book.Operate.ImportSpec (spec) where

import System.FilePath ((</>))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Interface.Controller.Book.Operate.Fixture
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Notice (Notice (..))


spec :: Spec
spec = describe "11.2 11.6 記録の操作のコマンド" $ do
    it
        "FR-IMP-001 FR-IMP-002 owl import defines a profile and imports a UTF-8 statement file with a BOM"
        $ withBook \root run -> do
            profile <-
                run
                    [ "import"
                    , "profile"
                    , "bank"
                    , "--date"
                    , "日付"
                    , "--amount"
                    , "金額"
                    , "--description"
                    , "摘要"
                    , "--balance"
                    , "残高"
                    ]
            outcomeExit profile `shouldBe` 0
            let
                file = root </> ".." </> "bank.csv"
            BS.writeFile
                file
                ( BS.pack [0xEF, 0xBB, 0xBF]
                    <> TE.encodeUtf8
                        (T.pack "摘要,日付,残高,金額\r\n機材の代金,2027/02/28,\"940,000\",\"-60,000\"\r\n利息,2027/02/28,\"940,001\",1\r\n")
                )
            imported <- run ["import", file, "--profile", "bank", "--account", "1012"]
            outcomeExit imported `shouldBe` 0
            noticeLines (outcomeNotice imported) `shouldSatisfy` any (T.isInfixOf (T.pack "rows 2 · new 2"))
            -- 同じ明細をもう一度取り込むことは、業務規則による拒否として示す（FR-IMP-004、終了コード 1）
            again <- run ["import", file, "--profile", "bank", "--account", "1012"]
            outcomeExit again `shouldBe` 1

    it "FR-IMP-002 owl import reads a CP932 statement with the profile's encoding" $
        withBook \root run -> do
            _ <-
                run
                    [ "import"
                    , "profile"
                    , "sjis"
                    , "--date"
                    , "日付"
                    , "--amount"
                    , "金額"
                    , "--description"
                    , "摘要"
                    , "--encoding"
                    , "cp932"
                    ]
            let
                file = root </> ".." </> "sjis.csv"
            BS.writeFile file (BS.pack cp932Statement)
            imported <- run ["import", file, "--profile", "sjis", "--account", "1012"]
            outcomeExit imported `shouldBe` 0
            noticeLines (outcomeNotice imported) `shouldSatisfy` any (T.isInfixOf (T.pack "rows 1 · new 1"))

    it "11.6 owl import exits 4 for a file it cannot read and 1 for a profile the book does not have" $
        withBook \root run -> do
            missing <- run ["import", root </> ".." </> "missing.csv", "--profile", "bank", "--account", "1012"]
            outcomeExit missing `shouldBe` 4
            let
                file = root </> ".." </> "bank.csv"
            BS.writeFile file (TE.encodeUtf8 (T.pack "摘要,日付,金額\r\n利息,2027/02/28,1\r\n"))
            unknown <- run ["import", file, "--profile", "none", "--account", "1012"]
            outcomeExit unknown `shouldBe` 1
            -- UTF-8 として読めない内容は記録せずに知らせる
            BS.writeFile file (BS.pack cp932Statement)
            _ <- run ["import", "profile", "bank", "--date", "日付", "--amount", "金額", "--description", "摘要"]
            unreadable <- run ["import", file, "--profile", "bank", "--account", "1012"]
            outcomeExit unreadable `shouldBe` 4
