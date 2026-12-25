-- | 納税者・締め・方針・科目・マスタのコマンド（設計書 11.2）のテスト。
module Interface.Controller.Book.Operate.SettingSpec (spec) where

import Test.Hspec

import Domain.Book (bookLedger, bookTaxpayer)
import Domain.Ledger.Journal (findDraftEntries)
import Domain.Shared.Actor (declaredUser)
import Domain.Taxpayer (findTaxpayer)
import Infrastructure.OpenBook
import Interface.Cli (parseInvocation)
import Interface.Controller.Book.Operate.Fixture
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Support.Commands (firstWord)
import Support.Store (testKeys, testPeer)


spec :: Spec
spec = describe "11.2 11.6 記録の操作のコマンド" $ do
    it "FR-TXP-001 registers the taxpayer once and refuses a second registration" $
        withBook \root run -> do
            (outcomeExit <$> run ["taxpayer", "register", "--legal-name", "山田太郎"]) `shouldReturn` 0
            (outcomeExit <$> run ["taxpayer", "register", "--legal-name", "山田太郎"]) `shouldReturn` 1
            book <- openBook testKeys testPeer (declaredUser "owner") root >>= either (fail . show) pure
            findTaxpayer (bookTaxpayer (openedState book)) `shouldSatisfy` maybe False (const True)

    it "FR-CLS-010 refuses to close a period outside every fiscal year" $
        withBook \_ run ->
            (outcomeExit <$> run ["close", "2031-01"]) `shouldReturn` 1

    it "FR-POL-001 B3 owl policy adopt and owl book rename record the change with its reason" $
        withBook \_ run -> do
            policy <-
                run ["policy", "adopt", "--from", "2027-04-01", "--rounding", "half-up", "--reason", "端数処理を四捨五入に統一"]
            (outcomeExit policy, outcomeNotice policy) `shouldSatisfy` ((== 0) . fst)
            renamed <- run ["book", "rename", "新しい帳簿", "--reason", "屋号の変更"]
            (outcomeExit renamed, outcomeNotice renamed) `shouldSatisfy` ((== 0) . fst)
            -- 理由のない変更は使い方の誤り（構文で拒む）
            parseInvocation ["book", "rename", "x"] `shouldSatisfy` either (const True) (const False)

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
