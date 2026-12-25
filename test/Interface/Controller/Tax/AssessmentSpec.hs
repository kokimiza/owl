{- | 税務判定の記録・再評価・照会のコマンド（設計書 6.16.1・6.16.4、FR-TAX-001〜004・008・014）を、
実際の帳簿と同梱の規則で動かす。
-}
module Interface.Controller.Tax.AssessmentSpec (spec) where

import Data.Foldable (for_)
import Data.Text (Text)
import Test.Hspec

import Data.Text qualified as T

import Interface.Cli (Command (..), LaunchError (..), parseInvocation)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Support.Commands


type Run = [String] -> IO Outcome


must :: Run -> [String] -> IO Outcome
must run args = do
    outcome <- run args
    (args, outcomeExit outcome, said outcome) `shouldSatisfy` \(_, code, _) -> code == 0
    pure outcome


contains :: Outcome -> [Text] -> Expectation
contains outcome parts = for_ parts \part -> said outcome `shouldSatisfy` T.isInfixOf part


lacks :: Outcome -> [Text] -> Expectation
lacks outcome parts = for_ parts \part -> said outcome `shouldNotSatisfy` T.isInfixOf part


-- | 規則・納税者・2027 年の課税期間と、仕入の取引を一つ記録した帳簿。取引の事実の ID を渡す。
withPurchase :: (Run -> String -> IO a) -> IO a
withPurchase body = withCommands \_ run -> do
    adopted <- must run ["deadlines", "adopt-rules", "--rules", "rules/jp"]
    version <- firstWord "jp-" adopted
    _ <- must run ["taxpayer", "register", "--legal-name", "山田太郎"]
    _ <-
        must
            run
            ( ["taxpayer", "profile", "add", "2027", "--from", "2027-01-01", "--to", "2027-12-31"]
                <> ["--type", "individual", "--filing", "blue", "--consumption-tax", "taxable"]
                <> ["--fiscal-year", "FY2027", "--rules", version]
            )
    fact <-
        must
            run
            ( ["add", "仕入", "--date", "2027-02-10", "--desc", "機材の購入", "--line", "1111:dr:110000"]
                <> ["--line", "2012:cr:110000", "--treatment", "有形固定資産計上", "--reason", "事業用の機材"]
            )
            >>= firstWord "EVT-"
    body run fact


qualified :: String
qualified = "consumption-tax.input-credit.qualified"


assessing :: String -> [String]
assessing fact =
    ["tax", "assess", fact, "--period", "2027", "--category", "taxable", "--rule", qualified]
        <> ["--amount", "100000", "--tax", "10000"]


answers :: [String]
answers =
    ["--answer", "input-credit.qualified-invoice-saved=yes", "--answer", "input-credit.book-entry=yes"]


spec :: Spec
spec = describe "6.16 owl tax" $ do
    it
        "FR-TAX-002 FR-TAX-004 FR-RUL-006 shows the grounds: the subject, the rule, its source and period of application"
        $ withPurchase \run fact -> do
            recorded <- must run (assessing fact <> ["--rate", "10"] <> answers)
            i <- firstWord "TAX-" recorded
            shown <- must run ["tax", "show", i]
            contains
                shown
                [ T.pack fact
                , "2027"
                , "10%"
                , "100,000"
                , "10,000"
                , T.pack qualified <> " version 1"
                , "消費税法第30条第7項"
                , "2026-12-19"
                , "From: 2023-10-01"
                , "TX-"
                , "Input tax credit: not evaluated"
                ]
            lacks shown ["Needs review"]
            listed <- must run ["tax", "list"]
            contains listed [T.pack i, T.pack fact]
    it "FR-TAX-008 says that the returns are not covered and that no authority made the judgement" $
        withPurchase \run fact -> do
            i <- must run (assessing fact <> ["--rate", "10"] <> answers) >>= firstWord "TAX-"
            shown <- must run ["tax", "show", i]
            contains
                shown
                ["not a judgement by the tax authorities", "does not prepare", "consumption tax return"]
    it "FR-RUL-003 needs review while a condition of the rule is unanswered or denied, and names it" $
        withPurchase \run fact -> do
            unanswered <- must run (assessing fact <> ["--rate", "10"] <> take 2 answers)
            contains unanswered ["Needs review", "input-credit.book-entry"]
            lacks unanswered ["input-credit.qualified-invoice-saved (not answered)"]
            denied <-
                must
                    run
                    (assessing fact <> ["--rate", "10"] <> take 2 answers <> ["--answer", "input-credit.book-entry=no"])
            contains denied ["Needs review", "input-credit.book-entry"]
            i <- firstWord "TAX-" denied
            shown <- must run ["tax", "show", i]
            contains shown ["Needs review", "input-credit.book-entry"]
    it "FR-RUL-003 needs review when no version of the rule applies to the tax period" $
        withPurchase \run fact -> do
            recorded <-
                must
                    run
                    ( ["tax", "assess", fact, "--period", "2027", "--category", "taxable"]
                        <> ["--rule", "consumption-tax.special-two-tenths"]
                    )
            contains recorded ["Needs review", "consumption-tax.special-two-tenths"]
    it "FR-TAX-014 a reassessment is a new record that keeps the earlier one and the reason" $
        withPurchase \run fact -> do
            old <- must run (assessing fact) >>= firstWord "TAX-"
            changed <-
                must run $
                    ["tax", "reassess", old, "--category", "taxable", "--rule", qualified, "--tax", "9000"]
                        <> answers
                        <> ["--reason", "税額の読み違い"]
            new <- case filter (/= old) (wordsWith "TAX-" changed) of
                i : _ -> pure i
                [] -> fail "no new assessment"
            before' <- must run ["tax", "show", old]
            contains before' ["Superseded", T.pack new, "税額の読み違い", "10,000"]
            after' <- must run ["tax", "show", new]
            contains after' ["9,000", T.pack old, "税額の読み違い", T.pack fact, "2027"]
            again <-
                run
                    ["tax", "reassess", old, "--category", "taxable", "--rule", qualified, "--reason", "二度目"]
            outcomeExit again `shouldBe` 1
            contains again ["E-TAX-"]
    it "FR-RUL-003 refuses an answer to a condition the rule does not have, and names the ones it has" $
        withPurchase \run fact -> do
            refused <-
                run
                    (assessing fact <> ["--rate", "10"] <> take 2 answers <> ["--answer", "input-credit.book-entri=yes"])
            outcomeExit refused `shouldBe` 1
            contains
                refused
                [ "E-RUL-003"
                , "input-credit.book-entri"
                , "input-credit.book-entry"
                , "input-credit.qualified-invoice-saved"
                ]
            -- 規則の版を選べないときも、その規則のどの版にもない前提は断る
            another <-
                run
                    ( ["tax", "assess", fact, "--period", "2027", "--category", "taxable"]
                        <> ["--rule", "consumption-tax.special-two-tenths", "--answer", "input-credit.book-entry=yes"]
                    )
            outcomeExit another `shouldBe` 1
            listed <- must run ["tax", "list"]
            wordsWith "TAX-" listed `shouldBe` []
    it "FR-RUL-003 refuses two answers to one condition, whether they agree or not" $
        withPurchase \run fact ->
            for_ ["yes", "no"] \second -> do
                refused <- run (assessing fact <> answers <> ["--answer", "input-credit.book-entry=" <> second])
                outcomeExit refused `shouldBe` 1
                contains refused ["E-SHR-010", "input-credit.book-entry"]
    it "FR-TAX-002 refuses a rate or a tax that contradicts the category" $
        withPurchase \run fact -> do
            let
                stated category figures' =
                    run
                        (["tax", "assess", fact, "--period", "2027", "--category", category, "--rule", qualified] <> figures')
            for_
                [ ("non-taxable", ["--rate", "10"])
                , ("not-subject", ["--tax", "1"])
                , ("export-exempt", ["--rate", "10"])
                , ("taxable", ["--rate", "0"])
                ]
                \(category, figures') -> do
                    refused <- stated category figures'
                    (category, outcomeExit refused) `shouldBe` (category, 1)
                    contains refused ["E-TAX-004"]
            for_
                [ ("non-taxable", ["--amount", "50000", "--tax", "0"])
                , ("export-exempt", ["--amount", "50000", "--rate", "0", "--tax", "0"])
                , ("taxable", ["--rate", "10", "--tax", "0"])
                ]
                \(category, figures') -> stated category figures' >>= \ok -> (category, outcomeExit ok) `shouldBe` (category, 0)
    it
        "FR-TAX-002 says what is missing or does not add up, instead of showing the assessment as settled"
        $ withPurchase \run fact -> do
            bare <-
                must
                    run
                    (["tax", "assess", fact, "--period", "2027", "--category", "taxable", "--rule", qualified] <> answers)
            contains
                bare
                ["not fully supported", "no evidence", "no tax rate", "no taxable amount", "no tax amount"]
            listed <- must run ["tax", "list"]
            contains listed ["not fully supported"]
            off <- must run (assessing fact <> ["--rate", "7.8"] <> answers)
            contains off ["not fully supported", "7,800", "10,000"]
            lacks off ["no tax rate"]
            -- 9.9 円の端数処理は、切り捨ても切り上げも合っているとみなす
            for_ [("8", True), ("9", False), ("10", False), ("11", True)] \(tax, differs) -> do
                small <-
                    must
                        run
                        ( ["tax", "assess", fact, "--period", "2027", "--category", "taxable", "--rule", qualified]
                            <> ["--rate", "10", "--amount", "99", "--tax", tax]
                        )
                (tax, T.isInfixOf "= 9.9" (said small)) `shouldBe` (tax, differs)
            untaxed <-
                must
                    run
                    ( ["tax", "assess", fact, "--period", "2027", "--category", "non-taxable", "--rule", qualified]
                        <> answers
                    )
            contains untaxed ["no evidence"]
            lacks untaxed ["no tax rate", "no tax amount"]
    it "FR-TAX-001 does not touch the journal" $
        withPurchase \run fact -> do
            before' <- said <$> must run ["journal", "list"]
            _ <- must run (assessing fact)
            after' <- said <$> must run ["journal", "list"]
            after' `shouldBe` before'
    it "FR-TAX-003 refuses an unknown period, rule, subject and rate, and records nothing" $
        withPurchase \run fact -> do
            for_
                [ ["tax", "assess", fact, "--period", "2031", "--category", "taxable", "--rule", qualified]
                , ["tax", "assess", fact, "--period", "2027", "--category", "taxable", "--rule", "no.such.rule"]
                , ["tax", "assess", "EVT-ffffffff", "--period", "2027", "--category", "taxable", "--rule", qualified]
                ,
                    [ "tax"
                    , "assess"
                    , fact
                    , "--period"
                    , "2027"
                    , "--category"
                    , "taxable"
                    , "--rule"
                    , qualified
                    , "--rate"
                    , "101"
                    ]
                , ["tax", "show", "TAX-ffffffff"]
                ]
                \args -> do
                    refused <- run args
                    (args, outcomeExit refused) `shouldBe` (args, 1)
            listed <- must run ["tax", "list"]
            wordsWith "TAX-" listed `shouldBe` []
    it "11.6 refuses a missing category, an unknown category and a reassessment without a reason" $
        for_
            [ ["tax"]
            , ["tax", "assess", "EVT-1", "--period", "2027", "--rule", "x"]
            , ["tax", "assess", "EVT-1", "--period", "2027", "--rule", "x", "--category", "free"]
            , ["tax", "reassess", "TAX-1", "--category", "taxable", "--rule", "x"]
            , ["tax", "show"]
            ]
            \args -> (args, parseInvocation args) `shouldBe` (args, Left (CommandUsage TaxCommand))
