-- | 記録の操作のコマンド（設計書 11.2、11.6）を実際の帳簿で動かす。
module Interface.Controller.Book.OperateSpec (spec) where

import Data.Word (Word8)
import System.Directory (createDirectory)
import System.FilePath ((</>))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Application.Command.Book.CreateBook (createBook)
import Application.Port.Resolve.Reference (displayFactIn, displayObservationIn)
import Domain.Book (bookAssets, bookDecisions, bookFacts, bookIngestion, bookLedger, bookTaxpayer)
import Domain.Decision (DecisionInput (..), allDecisions, decisionInput)
import Domain.Ingestion (Resolution (..), allObservations, observationId, observationResolution)
import Domain.Ledger.Journal (findDraftEntries)
import Domain.Shared.Actor (declaredUser)
import Domain.Taxpayer (findTaxpayer)
import Infrastructure.OpenBook
import Interface.Catalog.Language (Language (..))
import Interface.Cli
    ( Command (..)
    , Invocation (..)
    , LaunchError (..)
    , parseInvocation
    , usualSubject
    )
import Interface.Controller.Book.Operate (runOperation)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Support.AppFixtures (createRequest)
import Support.Commands (firstWord, wordsWith)
import Support.Store (testKeys, testPeer)
import Support.TempDir (withTempDir)

import Domain.Asset qualified as Asset


-- | 帳簿を作り、コマンドの引数を順に実行して結果を返す。
withBook :: (FilePath -> ([String] -> IO Outcome) -> IO a) -> IO a
withBook body = withTempDir \dir -> do
    let
        root = dir </> "book"
    createDirectory root
    blank <- openBook testKeys testPeer (declaredUser "owner") root >>= either (fail . show) pure
    code <- newRecoveryCode
    initial <- prepareBook blank code >>= either (fail . show) pure
    _ <- runUseCase initial (\env st -> createBook env st createRequest) >>= either (fail . show) pure
    body root (run root)
    where
        run root args = case parseInvocation (args <> ["--book", root]) of
            Right (Operate book operation) -> runOperation English usualSubject testKeys testPeer book operation
            other -> fail ("not an operation: " <> show other)


-- | 結果の文言に現れる仕訳の短縮 ID。
entriesIn :: Outcome -> [String]
entriesIn = wordsWith "JE-"


purchase :: [String]
purchase =
    [ "add"
    , "仕入"
    , "--date"
    , "2027-02-10"
    , "--desc"
    , "機材の購入"
    , "--line"
    , "1111:dr:100000"
    , "--line"
    , "2012:cr:100000"
    , "--treatment"
    , "有形固定資産計上"
    , "--reason"
    , "事業用の機材として資産計上"
    ]


purchaseAgain :: [String]
purchaseAgain = map (\w -> if w == "機材の購入" then "予備の機材の購入" else w) purchase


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
    it "FR-TXP-001 registers the taxpayer once and refuses a second registration" $
        withBook \root run -> do
            (outcomeExit <$> run ["taxpayer", "register", "--legal-name", "山田太郎"]) `shouldReturn` 0
            (outcomeExit <$> run ["taxpayer", "register", "--legal-name", "山田太郎"]) `shouldReturn` 1
            book <- openBook testKeys testPeer (declaredUser "owner") root >>= either (fail . show) pure
            findTaxpayer (bookTaxpayer (openedState book)) `shouldSatisfy` maybe False (const True)
    it "FR-CLS-010 refuses to close a period outside every fiscal year" $
        withBook \_ run ->
            (outcomeExit <$> run ["close", "2031-01"]) `shouldReturn` 1
    it "11.6 an operation on a folder without a book ends with exit code 4" $
        withTempDir \dir -> case parseInvocation ["post", "JE-00000000", "--book", dir] of
            Right (Operate book operation) -> do
                outcome <- runOperation English usualSubject testKeys testPeer book operation
                outcomeExit outcome `shouldBe` 4
            other -> expectationFailure (show other)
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

    it "FR-POL-001 B3 owl policy adopt and owl book rename record the change with its reason" $
        withBook \_ run -> do
            policy <-
                run ["policy", "adopt", "--from", "2027-04-01", "--rounding", "half-up", "--reason", "端数処理を四捨五入に統一"]
            (outcomeExit policy, outcomeNotice policy) `shouldSatisfy` ((== 0) . fst)
            renamed <- run ["book", "rename", "新しい帳簿", "--reason", "屋号の変更"]
            (outcomeExit renamed, outcomeNotice renamed) `shouldSatisfy` ((== 0) . fst)
            -- 理由のない変更は使い方の誤り（構文で拒む）
            parseInvocation ["book", "rename", "x"] `shouldSatisfy` either (const True) (const False)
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

    it "FR-ACC-001 FR-ACC-003 FR-MST-003 owl account maintains accounts and sub-accounts" $
        withBook \_ run -> do
            exits <-
                traverse
                    (fmap outcomeExit . run)
                    [ ["account", "add", "5190", "研究費", "--parent", "51"]
                    , ["account", "rename", "5190", "5191", "研究開発費", "--reason", "名称を改める"]
                    , ["account", "move", "5191", "50", "--reason", "売上原価に含める"]
                    , ["account", "deactivate", "5191", "--reason", "使わない"]
                    , ["account", "reactivate", "5191", "--reason", "再び使う"]
                    , ["account", "subaccount", "add", "1012", "01", "みずほ銀行"]
                    , ["account", "subaccount", "change", "1012", "01", "02", "みずほ銀行 本店", "--reason", "支店を示す"]
                    , ["account", "subaccount", "deactivate", "1012", "02", "--reason", "解約"]
                    , ["account", "subaccount", "reactivate", "1012", "02", "--reason", "再開"]
                    , ["account", "subaccount-requirement", "1012", "required", "--reason", "口座を必ず示す"]
                    ]
            exits `shouldBe` replicate 10 0
            -- 変更の前のコードはもうない
            (outcomeExit <$> run ["account", "deactivate", "5190", "--reason", "x"]) `shouldReturn` 1
    it "FR-MST-001 FR-MST-004 owl master maintains offices and counterparties" $
        withBook \_ run -> do
            office <-
                run
                    ["master", "office", "add", "--name", "支店", "--address", "大阪府大阪市", "--opened-on", "2027-04-01"]
            branch <- firstWord "OFF-" office
            party <-
                run ["master", "counterparty", "add", "--name", "山田商事", "--role", "supplier", "--role", "customer"]
            cp <- firstWord "CP-" party
            exits <-
                traverse
                    (fmap outcomeExit . run)
                    [
                        [ "master"
                        , "office"
                        , "change"
                        , branch
                        , "--name"
                        , "大阪支店"
                        , "--address"
                        , "大阪府大阪市北区"
                        , "--opened-on"
                        , "2027-04-01"
                        , "--reason"
                        , "名称を改める"
                        ]
                    , ["master", "office", "set-primary", branch, "--reason", "本店の移転"]
                    ,
                        [ "master"
                        , "counterparty"
                        , "change"
                        , cp
                        , "--name"
                        , "山田商事株式会社"
                        , "--role"
                        , "supplier"
                        , "--reason"
                        , "法人成り"
                        ]
                    , ["master", "counterparty", "deactivate", cp, "--reason", "取引の終了"]
                    , ["master", "counterparty", "reactivate", cp, "--reason", "取引の再開"]
                    ]
            exits `shouldBe` replicate 5 0
            -- 主たる拠点は後継なしに閉じられない（MS2）
            (outcomeExit <$> run ["master", "office", "close", branch, "--date", "2027-12-31", "--reason", "閉鎖"])
                `shouldReturn` 1
    it "FR-MST-005 MS8 owl master template registers a template and applies it as a draft only" $
        withBook \root run -> do
            added <-
                run
                    [ "master"
                    , "template"
                    , "add"
                    , "--name"
                    , "家賃"
                    , "--desc"
                    , "事務所の家賃"
                    , "--term"
                    , "やちん"
                    , "--line"
                    , "5113:dr"
                    , "--line"
                    , "1012:cr"
                    ]
            template <- firstWord "TPL-" added
            applied <-
                run
                    [ "master"
                    , "template"
                    , "apply"
                    , template
                    , "--date"
                    , "2027-03-25"
                    , "--amount"
                    , "1=80000"
                    , "--amount"
                    , "2=80000"
                    , "--reason"
                    , "3 月分"
                    ]
            entry <- firstWord "JE-" applied
            book <- openBook testKeys testPeer (declaredUser "owner") root >>= either (fail . show) pure
            length (findDraftEntries (bookLedger (openedState book))) `shouldBe` 1
            posted <- run ["post", entry]
            outcomeExit posted `shouldBe` 0
            exits <-
                traverse
                    (fmap outcomeExit . run)
                    [ ["master", "template", "deactivate", template, "--reason", "転居"]
                    , ["master", "template", "apply", template, "--date", "2027-04-25", "--reason", "停止中"]
                    , ["master", "template", "reactivate", template, "--reason", "契約の継続"]
                    ,
                        [ "master"
                        , "template"
                        , "change"
                        , template
                        , "--name"
                        , "地代家賃"
                        , "--desc"
                        , "家賃"
                        , "--line"
                        , "5113:dr:90000"
                        , "--line"
                        , "1012:cr:90000"
                        , "--reason"
                        , "値上げ"
                        ]
                    ]
            exits `shouldBe` [0, 1, 0, 0]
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


draftsLeft :: FilePath -> IO Int
draftsLeft root = do
    book <- openBook testKeys testPeer (declaredUser "owner") root >>= either (fail . show) pure
    pure (length (findDraftEntries (bookLedger (openedState book))))


-- | CP932 の明細：見出し（摘要,日付,残高,金額）と利息の 1 行。
cp932Statement :: [Word8]
cp932Statement =
    [ 0x93
    , 0x45
    , 0x97
    , 0x76
    , 0x2c
    , 0x93
    , 0xfa
    , 0x95
    , 0x74
    , 0x2c
    , 0x8e
    , 0x63
    , 0x8d
    , 0x82
    , 0x2c
    , 0x8b
    , 0xe0
    , 0x8a
    , 0x7a
    , 0x0d
    , 0x0a
    , 0x97
    , 0x98
    , 0x91
    , 0xa7
    , 0x2c
    , 0x32
    , 0x30
    , 0x32
    , 0x37
    , 0x2f
    , 0x30
    , 0x32
    , 0x2f
    , 0x32
    , 0x38
    , 0x2c
    , 0x39
    , 0x34
    , 0x30
    , 0x30
    , 0x30
    , 0x31
    , 0x2c
    , 0x31
    , 0x0d
    , 0x0a
    ]
