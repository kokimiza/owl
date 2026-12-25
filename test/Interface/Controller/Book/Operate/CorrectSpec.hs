-- | 訂正と会計判断のコマンド（設計書 11.2）のテスト。
module Interface.Controller.Book.Operate.CorrectSpec (spec) where

import System.FilePath ((</>))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Application.Port.Resolve.Reference (displayFactIn, displayObservationIn)
import Domain.Book (bookDecisions, bookFacts, bookIngestion)
import Domain.Decision (DecisionInput (..), allDecisions, decisionInput)
import Domain.Ingestion (Resolution (..), allObservations, observationId, observationResolution)
import Domain.Shared.Actor (declaredUser)
import Infrastructure.OpenBook
import Interface.Cli (Command (..), LaunchError (..), parseInvocation)
import Interface.Controller.Book.Operate.Fixture
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Support.Commands (firstWord, wordsWith)
import Support.Store (testKeys, testPeer)


spec :: Spec
spec = describe "11.2 11.6 記録の操作のコマンド" $ do
    it
        "FR-EVT-005 FR-DEC-001 owl event revise, owl decide new and owl assess error record the corrections"
        $ withBook \_ run -> do
            added <- run purchase
            fact <- case wordsWith "EVT-" added of
                f : _ -> pure f
                [] -> fail ("no event in " <> show added)
            entry <- case entriesIn added of
                e : _ -> pure e
                [] -> fail ("no journal entry in " <> show added)
            revised <-
                run
                    [ "event"
                    , "revise"
                    , fact
                    , "--add-info"
                    , "--kind"
                    , "仕入"
                    , "--date"
                    , "2027-02-10"
                    , "--desc"
                    , "機材の購入（型番を追記）"
                    , "--amount"
                    , "100000"
                    , "--reason"
                    , "型番を追記"
                    ]
            (outcomeExit revised, outcomeNotice revised) `shouldSatisfy` ((== 0) . fst)
            proposed <-
                run
                    [ "decide"
                    , "new"
                    , fact
                    , "--kind"
                    , "classification"
                    , "--treatment"
                    , "費用計上"
                    , "--date"
                    , "2027-02-10"
                    , "--no-posting"
                    , "--why"
                    , "分類の確認だけ"
                    , "--reason"
                    , "少額のため費用として扱う"
                    , "--propose"
                    ]
            (outcomeExit proposed, outcomeNotice proposed) `shouldSatisfy` ((== 0) . fst)
            assessed <-
                run
                    [ "assess"
                    , "error"
                    , entry
                    , "--existed"
                    , "yes:請求書があった"
                    , "--obtainable"
                    , "yes:手元にあった"
                    , "--reasonable"
                    , "no:金額を読み違えた"
                    , "--conclusion"
                    , "current"
                    , "--reason"
                    , "当期の誤謬"
                    , "--standard"
                    , "ias8"
                    ]
            (outcomeExit assessed, outcomeNotice assessed) `shouldSatisfy` ((== 0) . fst)
            -- 存在しない事実の改訂は業務規則による拒否（終了コード 1）で、帳簿は変えない
            missing <-
                run
                    [ "event"
                    , "revise"
                    , "EVT-ffffffff"
                    , "--correct"
                    , "--kind"
                    , "仕入"
                    , "--date"
                    , "2027-02-10"
                    , "--desc"
                    , "x"
                    , "--amount"
                    , "1"
                    , "--reason"
                    , "r"
                    ]
            outcomeExit missing `shouldBe` 1

    it "FR-COR-001 FR-EVT-007 FR-DEC-009 owl amend chooses the correction by the kind of the record" $
        withBook \_ run -> do
            added <- run purchase
            entry <- firstWord "JE-" added
            fact <- firstWord "EVT-" added
            revised <-
                run
                    [ "amend"
                    , fact
                    , "--correct"
                    , "--kind"
                    , "仕入"
                    , "--date"
                    , "2027-02-10"
                    , "--desc"
                    , "機材の購入"
                    , "--amount"
                    , "90000"
                    , "--reason"
                    , "金額の誤り"
                    ]
            (outcomeExit revised, outcomeNotice revised) `shouldSatisfy` ((== 0) . fst)
            corrected <-
                run
                    [ "amend"
                    , entry
                    , "--method"
                    , "correct"
                    , "--kind"
                    , "measurement"
                    , "--treatment"
                    , "有形固定資産計上"
                    , "--date"
                    , "2027-02-10"
                    , "--line"
                    , "1111:dr:90000"
                    , "--line"
                    , "2012:cr:90000"
                    , "--desc"
                    , "機材の購入（訂正）"
                    , "--post"
                    , "--change"
                    , "estimate"
                    , "--reason"
                    , "金額の誤り"
                    ]
            (outcomeExit corrected, outcomeNotice corrected) `shouldSatisfy` ((== 0) . fst)
            -- 元の仕訳は残り、訂正の仕訳が確定している
            length (entriesIn corrected) `shouldBe` 1
            parseInvocation ["amend", "XX-1", "--reason", "r"] `shouldBe` Left (CommandUsage Amend)

    it "FR-MAT-005 owl amend OBS moves the observation to another event in one transaction" $
        withBook \root run -> do
            _ <- run ["import", "profile", "bank", "--date", "日付", "--amount", "金額", "--description", "摘要"]
            let
                file = root </> ".." </> "bank.csv"
            BS.writeFile file (TE.encodeUtf8 (T.pack "摘要,日付,金額\r\n機材の代金,2027/02/28,-60000\r\n"))
            _ <- run ["import", file, "--profile", "bank", "--account", "1012"]
            wrong <- run purchase >>= firstWord "EVT-"
            right <- run purchaseAgain >>= firstWord "EVT-"
            old <- openBook testKeys testPeer (declaredUser "owner") root >>= either (fail . show) pure
            observation <- case allObservations (bookIngestion (openedState old)) of
                [o] -> pure (T.unpack (displayObservationIn (bookIngestion (openedState old)) (observationId o)))
                others -> fail ("expected one observation, got " <> show (length others))
            -- 対応付けていない観測情報は付け替えられない
            (outcomeExit <$> run ["amend", observation, right, "--reason", "まだ"]) `shouldReturn` 1
            (outcomeExit <$> run ["match", "confirm", observation, wrong, "--reason", "金額が同じ"]) `shouldReturn` 0
            (outcomeExit <$> run ["amend", observation, right, "--reason", "別の購入の支払"]) `shouldReturn` 0
            new <- openBook testKeys testPeer (declaredUser "owner") root >>= either (fail . show) pure
            length (openedTxHistory new) `shouldBe` length (openedTxHistory old) + 2
            case map observationResolution (allObservations (bookIngestion (openedState new))) of
                [Identified fact _ _] ->
                    displayFactIn (bookFacts (openedState new)) fact `shouldBe` T.pack right
                other -> expectationFailure (show other)

    it "FR-DEC-001 owl decide new records the basis facts it was given" $
        withBook \root run -> do
            added <- run purchase
            fact <- firstWord "EVT-" added
            decided <-
                run
                    [ "decide"
                    , "new"
                    , fact
                    , "--kind"
                    , "classification"
                    , "--treatment"
                    , "費用計上"
                    , "--date"
                    , "2027-02-10"
                    , "--no-posting"
                    , "--basis"
                    , "使用期間=1年未満"
                    , "--reason"
                    , "少額"
                    ]
            (outcomeExit decided, outcomeNotice decided) `shouldSatisfy` ((== 0) . fst)
            book <- openBook testKeys testPeer (declaredUser "owner") root >>= either (fail . show) pure
            concatMap (inputBasisFacts . decisionInput) (allDecisions (bookDecisions (openedState book)))
                `shouldContain` [("使用期間", "1年未満")]
