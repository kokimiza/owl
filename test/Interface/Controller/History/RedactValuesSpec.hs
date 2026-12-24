-- | 記録した自由記述の値の一覧と抹消のコマンド（@owl redact@、設計書 9.15.3・11.2）。
module Interface.Controller.History.RedactValuesSpec (spec) where

import Data.Foldable (for_)
import Data.Text (Text)
import System.FilePath (takeDirectory, (</>))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Text qualified as T

import Interface.Cli
    ( Command (Redact)
    , Invocation (..)
    , LaunchError (..)
    , RedactionAction (..)
    , parseInvocation
    )
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Support.Commands


-- | 仕訳の下書きと、控えのメモを付けて結び付けた証憑のある帳簿。
withLinked :: (([String] -> IO Outcome) -> String -> IO a) -> IO a
withLinked body = withCommands \root run -> do
    let
        file = takeDirectory root </> "receipt.pdf"
        must args = do
            outcome <- run args
            (args, outcomeExit outcome, said outcome) `shouldSatisfy` \(_, code, _) -> code == 0
            pure outcome
    drafted <-
        must
            [ "journal"
            , "new"
            , "--date"
            , "2027-02-15"
            , "--desc"
            , "山田花子の治療費"
            , "--line"
            , "5110:dr:3000"
            , "--line"
            , "1011:cr:3000"
            , "--reason"
            , "手入力"
            ]
    entry <- firstWord "JE-" drafted
    BS.writeFile file "PDF bytes"
    added <-
        must
            [ "evidence"
            , "add"
            , file
            , "--electronic"
            , "--date"
            , "2027-02-15"
            , "--amount"
            , "3000"
            , "--counterparty"
            , "医院"
            ]
    evidence <- firstWord "EVD-" added
    _ <- must ["evidence", "link", evidence, entry, "--note", "花子さんには内緒"]
    body run entry


-- | 一覧の行から、文字列を含む値の Tx と番号を読む。
valueWith :: Text -> Outcome -> IO (String, String)
valueWith text outcome = case [T.words line | line <- T.lines (said outcome), text `T.isInfixOf` line] of
    (tx : number : _) : _ -> pure (T.unpack tx, T.unpack (T.dropAround (`elem` ("[]" :: String)) number))
    _ -> fail ("not listed: " <> show outcome)


spec :: Spec
spec = describe "Interface.Controller.History.RedactValues" $ do
    it
        "9.15.3 lists the values of a record, plans without --yes (exit 5), erases with it, and shows them as erased"
        $ withLinked \run entry -> do
            listed <- run ["redact", entry]
            outcomeExit listed `shouldBe` 0
            said listed `shouldSatisfy` T.isInfixOf "山田花子の治療費"
            (tx, number) <- valueWith "花子さんには内緒" listed
            let
                erase extra = run (["redact", tx, "--value", number, "--reason", "本人の求め"] <> extra)
            planned <- erase []
            outcomeExit planned `shouldBe` 5
            said planned `shouldSatisfy` T.isInfixOf "花子さんには内緒"
            said planned `shouldSatisfy` T.isInfixOf "Nothing has been erased yet"
            run ["redact", entry] `shouldReturn` listed
            done <- erase ["--yes"]
            outcomeExit done `shouldBe` 0
            after' <- run ["redact", entry]
            said after' `shouldSatisfy` (not . T.isInfixOf "花子さんには内緒")
            said after' `shouldSatisfy` T.isInfixOf "(erased)"
            -- 二度目は、消す値がもうない
            again <- erase ["--yes"]
            outcomeExit again `shouldBe` 1
            said again `shouldSatisfy` T.isInfixOf "E-RED-002"
            -- 経緯は履歴に残る
            history <- run ["log"]
            said history `shouldSatisfy` T.isInfixOf "本人の求め"
    it
        "E-PRS-002 refuses the description of a journal entry when its retention cannot be calculated, and says so"
        $ withLinked \run entry -> do
            (tx, number) <- valueWith "山田花子の治療費" =<< run ["redact", entry]
            refused <- run ["redact", tx, "--value", number, "--reason", "本人の求め", "--yes"]
            outcomeExit refused `shouldBe` 1
            said refused `shouldSatisfy` T.isInfixOf "E-PRS-002"
            said refused `shouldSatisfy` T.isInfixOf "retention period cannot be calculated"
            said <$> run ["redact", entry] >>= (`shouldSatisfy` T.isInfixOf "山田花子の治療費")
    it "refuses a number the Tx does not have, an unknown record and an unknown Tx" $
        withLinked \run entry -> do
            (tx, _) <- valueWith "山田花子の治療費" =<< run ["redact", entry]
            missing <- run ["redact", tx, "--value", "99", "--reason", "x", "--yes"]
            (outcomeExit missing, T.isInfixOf "99" (said missing)) `shouldBe` (1, True)
            outcomeExit <$> run ["redact", "JE-00000000"] `shouldReturn` 1
            outcomeExit <$> run ["redact", "TX-00000000", "--value", "0", "--reason", "x"] `shouldReturn` 1
    describe "引数" $ do
        it "reads the listing and the erasure, with several numbers once each" $ do
            parseInvocation ["redact", "JE-1"] `shouldBe` Right (RedactBook "." (ListValuesAction "JE-1"))
            case parseInvocation ["redact", "TX-1", "--value", "3,1,3", "--reason", "x", "--yes", "--book", "b"] of
                Right (RedactBook "b" (RedactValuesAction "TX-1" numbers "x" True)) -> foldr (:) [] numbers `shouldBe` [3, 1]
                other -> expectationFailure (show other)
        it "refuses an incomplete erasure as a usage error" $
            for_
                [ ["redact"]
                , ["redact", "TX-1", "--yes"]
                , ["redact", "TX-1", "--value", "1"]
                , ["redact", "TX-1", "--value", "1", "--reason", " "]
                , ["redact", "TX-1", "--value", "", "--reason", "x"]
                , ["redact", "TX-1", "--value", "1,a", "--reason", "x"]
                , ["redact", "TX-1", "--reason", "x", "--yes"]
                , ["redact", "TX-1", "TX-2"]
                ]
                \args -> parseInvocation args `shouldBe` Left (CommandUsage Redact)
