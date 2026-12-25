{- | 法定保存の記録と原本の例外的な削除（設計書 6.20・9.15）を、コマンドから実際の帳簿と保存先で通す。

原本の取得日は端末の時計で決まるので、今日を含む年度の帳簿を使う。
-}
module Interface.Controller.Compliance.RecordsSpec (spec) where

import Data.Foldable (traverse_)
import Data.Time.Calendar (Day, fromGregorian, toGregorian)
import Data.Time.Clock (getCurrentTime, utctDay)
import System.Directory (listDirectory)
import System.FilePath (takeDirectory, (</>))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Text qualified as T

import Application.Port.Book.CreateBook (CreateBookRequest (..))
import Application.Port.Resolve.Input (OfficeRequest (..))
import Domain.Book.Settings (EntityKind (..))
import Interface.Cli (Command (..), LaunchError (..), parseInvocation)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Support.AppFixtures (createRequest)
import Support.Commands


-- | 今日を含む暦年の、個人事業の帳簿に、規則・納税者・課税期間と、電子取引の原本を一つ記録した状態。
withElectronic
    :: (FilePath -> ([String] -> IO Outcome) -> String -> String -> IO a) -> IO a
withElectronic body = do
    today <- utctDay <$> getCurrentTime
    let
        (year, _, _) = toGregorian today
        from = fromGregorian year 1 1
        to = fromGregorian year 12 31
        period = show year
    withCommandsIn (soleProprietor from to) \root run -> do
        let
            file = takeDirectory root </> "invoice.pdf"
            must args = do
                outcome <- run args
                (args, outcomeExit outcome, said outcome) `shouldSatisfy` \(_, code, _) -> code == 0
                pure outcome
        adopted <- must ["deadlines", "adopt-rules", "--rules", "rules/jp"]
        version <- firstWord "jp-" adopted
        _ <- must ["taxpayer", "register", "--legal-name", "山田太郎"]
        _ <-
            must
                ( ["taxpayer", "profile", "add", period, "--from", show from, "--to", show to]
                    <> ["--type", "individual", "--filing", "blue", "--consumption-tax", "taxable"]
                    <> ["--fiscal-year", "FY" <> period, "--rules", version]
                )
        BS.writeFile file "PDF bytes"
        evidence <-
            must
                [ "evidence"
                , "add"
                , file
                , "--electronic"
                , "--date"
                , show today
                , "--amount"
                , "1100"
                , "--counterparty"
                , "山田商事"
                ]
                >>= firstWord "EVD-"
        body root run period evidence


soleProprietor :: Day -> Day -> CreateBookRequest
soleProprietor from to =
    createRequest {
        cbEntityKind = SoleProprietor
        , cbYearStart = from
        , cbYearEnd = to
        , cbOffice = OfficeRequest "本店" Nothing "東京都千代田区" from
        }


originals :: FilePath -> IO [FilePath]
originals root = listDirectory (root </> "originals")


spec :: Spec
spec = describe "6.20 9.15 法定保存の記録と原本の削除のコマンド" $ do
    it
        "FR-PRS-005 FR-ETX-002 FR-ETX-004 becomes compliant only after the obligation, a measure and the practice are recorded"
        $ withElectronic \_ run period evidence -> do
            let
                assessed = said <$> run ["compliance", "reassess", "--evidence", evidence]
            start <- assessed
            start `shouldNotSatisfy` T.isInfixOf " compliant\n"
            obliged <-
                run
                    [ "compliance"
                    , "oblige"
                    , evidence
                    , "--period"
                    , period
                    , "--category"
                    , "other-documents"
                    , "--deduction"
                    , "yes"
                    , "--base-day"
                    , period <> "-01-31"
                    ]
            (outcomeExit obliged, wordsWith "OBL-" obliged) `shouldSatisfy` \(code, ids) -> code == 0 && not (null ids)
            measured <-
                run ["compliance", "measure", evidence, "--measure", "timestamp-applied", "--detail", "受領後すぐに付与"]
            outcomeExit measured `shouldBe` 0
            -- 答えていない前提が一つでもあれば、適合としない
            partly <-
                run
                    [ "compliance"
                    , "practice"
                    , period
                    , "--search"
                    , "paper-output"
                    , "--answer"
                    , "etx.readable-display=yes"
                    ]
            outcomeExit partly `shouldBe` 0
            assessed >>= (`shouldNotSatisfy` T.isInfixOf " compliant\n")
            fully <-
                run
                    ( ["compliance", "practice", period, "--search", "paper-output"]
                        <> concat
                            [ ["--answer", condition <> "=yes"]
                            | condition <-
                                [ "etx.readable-display"
                                , "etx.system-documentation"
                                , "etx.download-on-request"
                                , "etx.organized-printout"
                                ]
                            ]
                    )
            outcomeExit fully `shouldBe` 0
            assessed >>= (`shouldSatisfy` T.isInfixOf " compliant\n")
    it "FR-ETX-004 FR-RUL-003 refuses an answer to a condition no rule has, and two answers to one" $
        withElectronic \_ run period _ -> do
            let
                answered given =
                    run
                        ( ["compliance", "practice", period, "--search", "paper-output"]
                            <> concat [["--answer", g] | g <- given]
                        )
            misspelt <- answered ["etx.readable-display=yes", "etx.readable-displey=yes"]
            (outcomeExit misspelt, T.isInfixOf "etx.readable-displey" (said misspelt)) `shouldBe` (1, True)
            said misspelt `shouldSatisfy` T.isInfixOf "E-RUL-003"
            twice <- answered ["etx.readable-display=no", "etx.readable-display=yes"]
            (outcomeExit twice, T.isInfixOf "E-SHR-010" (said twice)) `shouldBe` (1, True)
    it
        "FR-PRS-007 DEC-022 refuses to delete an original, or to end the obligation, while the retention period runs"
        $ withElectronic \root run period evidence -> do
            obligation <-
                run
                    [ "compliance"
                    , "oblige"
                    , evidence
                    , "--period"
                    , period
                    , "--category"
                    , "other-documents"
                    , "--deduction"
                    , "no"
                    , "--base-day"
                    , period <> "-01-31"
                    ]
                    >>= firstWord "OBL-"
            released <- run ["compliance", "release", obligation, "--reason", "不要"]
            (outcomeExit released, said released) `shouldSatisfy` \(code, text) -> code == 1 && T.isInfixOf "E-PRS-002" text
            refused <- run ["redact", evidence, "--original", "--reason", "本人の求め", "--yes"]
            (outcomeExit refused, said refused) `shouldSatisfy` \(code, text) -> code == 1 && T.isInfixOf "E-PRS-002" text
            length <$> originals root `shouldReturn` 1
    it "DEC-022 9.15 shows the impact first, deletes with --yes, and can be run again" $
        withElectronic \root run _ evidence -> do
            _ <- run ["compliance", "classify", evidence, "--as", "reference", "--reason", "取引に使わない控え"]
            planned <- run ["redact", evidence, "--original", "--reason", "本人の求め"]
            (outcomeExit planned, said planned) `shouldSatisfy` \(code, text) -> code == 5 && T.isInfixOf "--yes" text
            length <$> originals root `shouldReturn` 1
            deleted <- run ["redact", evidence, "--original", "--reason", "本人の求め", "--yes"]
            (outcomeExit deleted, said deleted) `shouldSatisfy` ((== 0) . fst)
            originals root `shouldReturn` []
            -- 証憑の記録は残り、同じ操作のやり直しは記録を重ねずに成功する
            shown <- run ["evidence", "show", evidence]
            (outcomeExit shown, said shown) `shouldSatisfy` \(code, text) -> code == 0 && T.isInfixOf "Original deleted" text
            again <- run ["redact", evidence, "--original", "--reason", "本人の求め", "--yes"]
            (outcomeExit again, said again) `shouldSatisfy` ((== 0) . fst)
    it "9.15 does not delete another file that took the place of the original" $
        withElectronic \root run _ evidence -> do
            _ <- run ["compliance", "classify", evidence, "--as", "reference", "--reason", "控え"]
            names <- originals root
            traverse_ (\name -> BS.writeFile (root </> "originals" </> name) "someone else's file") names
            kept <- run ["redact", evidence, "--original", "--reason", "本人の求め", "--yes"]
            outcomeExit kept `shouldBe` 4
            originals root `shouldReturn` names
    it "FR-EVD-001 evidence add records the kind of the document, and evidence show names it" $
        withElectronic \root run period evidence -> do
            said <$> run ["evidence", "show", evidence] >>= (`shouldSatisfy` T.isInfixOf "other:electronic")
            let
                file = takeDirectory root </> "receipt.pdf"
                add kind =
                    [ "evidence"
                    , "add"
                    , file
                    , "--electronic"
                    , "--date"
                    , period <> "-01-31"
                    , "--amount"
                    , "500"
                    , "--counterparty"
                    , "山田商事"
                    , "--kind"
                    , kind
                    ]
            BS.writeFile file "another PDF"
            receipt <- run (add "receipt") >>= firstWord "EVD-"
            said <$> run ["evidence", "show", receipt] >>= (`shouldSatisfy` T.isInfixOf "receipt")
            parseInvocation (add "bill") `shouldBe` Left (CommandUsage Evidence)
            parseInvocation (add "other: ") `shouldBe` Left (CommandUsage Evidence)
    it
        "FR-EVD-007 FR-RUL-005 waive takes a rule of the book as the legal exception, and only one reason"
        $ withElectronic \_ run _ _ -> do
            let
                waive options = ["evidence", "waive", "EVT-00000000"] <> options <> ["--reason", "x"]
            unknown <- run (waive ["--legal-exception", "no-version"])
            (outcomeExit unknown, said unknown) `shouldSatisfy` \(code, text) -> code == 1 && T.isInfixOf "E-SHR-005" text
            parseInvocation (waive ["--lost", "--legal-exception", "a@1"])
                `shouldBe` Left (CommandUsage Evidence)
    it "FR-PRS-001 refuses a category that is already recorded, and unknown words are a usage error" $
        withElectronic \_ run _ evidence -> do
            same <- run ["compliance", "classify", evidence, "--as", "electronic", "--reason", "同じ"]
            outcomeExit same `shouldBe` 1
            let
                refusedBy command args = parseInvocation args `shouldBe` Left (CommandUsage command)
            refusedBy Compliance ["compliance", "classify", evidence, "--as", "unknown", "--reason", "x"]
            refusedBy Compliance ["compliance", "measure", evidence, "--measure", "regulation", "--detail", "x"]
            refusedBy Compliance ["compliance", "measure", evidence, "--measure", "other: ", "--detail", "x"]
            refusedBy Compliance ["compliance", "release", "OBL-1", "--reason", "x", "--period", "2027"]
            refusedBy Redact ["redact", evidence, "--reason", "x", "--yes"]
            refusedBy Redact ["redact", evidence, "--original", "--yes"]
