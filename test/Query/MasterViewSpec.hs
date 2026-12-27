-- | 読み取りモデル：マスタの一覧（科目表・拠点・取引先。11.7、FR-MST-002、FR-MST-006）。
module Query.MasterViewSpec (spec) where

import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Test.Hspec

import Application.Command.Chart.AddSubaccount (addSubaccount)
import Application.Command.Chart.DeactivateAccount (deactivateAccount)
import Application.Command.Env (Committed (..))
import Application.Command.Master.DeactivateCounterparty (deactivateCounterparty)
import Application.Command.Master.RegisterCounterparty (registerCounterparty)
import Application.Port.Chart.AddSubaccount (AddSubaccountRequest (..))
import Application.Port.Chart.DeactivateAccount (DeactivateAccountRequest (..))
import Application.Port.Master.DeactivateCounterparty (DeactivateCounterpartyRequest (..))
import Application.Port.Master.RegisterCounterparty
    ( RegisterCounterpartyRequest (..)
    , RegisterCounterpartyResponse (..)
    )
import Application.Port.Resolve.Input (CounterpartyRequest (..))
import Domain.Book
    ( BookState
    , applyEvent
    , bookChart
    , bookCounterparties
    , bookJournalTemplates
    , bookLedger
    , bookOffices
    )
import Domain.Book.Account (AccountType (..), Side (..), code, findAllAccounts)
import Domain.Event (DomainEvent (..))
import Domain.Ledger.JournalEntry
    ( DraftInput (..)
    , EntryKind (..)
    , JournalEvent (..)
    , LineInput (..)
    , Origin (..)
    , createDraftEntry
    , findEntry
    , lineTags
    , reverseEntry
    )
import Domain.Management.Tags (emptyLineTags)
import Domain.Master.Counterparty (CounterpartyRole (..))
import Query.MasterView
import Support.AppFixtures (bookCreated, envOn, expectCommitted, withTemplate)
import Support.Fixtures (day, expectJust, expectRight, mkId, pos, why)
import Support.ManagementFixtures (accountEvents, stateOf)

import Domain.Book.Account qualified as Account


-- | 二つの取引先（一つは使用を停止）と、普通預金の補助科目を足し、雑費の使用を停止した帳簿。
populated :: IO BookState
populated = do
    s0 <- bookCreated
    let
        register s seed name kana =
            expectCommitted
                ( registerCounterparty
                    (envOn seed)
                    s
                    (RegisterCounterpartyRequest (CounterpartyRequest name kana Nothing Nothing Nothing (Supplier :| [])))
                )
    c1 <- register s0 2 "東京商事" (Just "トウキョウショウジ")
    c2 <- register (committedState c1) 3 "大阪物産" Nothing
    c3 <-
        expectCommitted
            ( deactivateCounterparty
                (envOn 4)
                (committedState c2)
                (DeactivateCounterpartyRequest (responseCounterparty (committedResponse c2)) "取引終了")
            )
    c4 <-
        expectCommitted
            (addSubaccount (envOn 5) (committedState c3) (AddSubaccountRequest "1012" "01" "みどり銀行"))
    committedState
        <$> expectCommitted
            (deactivateAccount (envOn 6) (committedState c4) (DeactivateAccountRequest "5199" "使わない"))


codesIn :: [ChartRow] -> [Text]
codesIn = map chartCode


codesOf :: ChartSection -> [ChartRow]
codesOf = sectionRows


spec :: Spec
spec = do
    describe "FR-MST-002 FR-MST-006 chartView：会計要素別・親子・コード順" $ do
        it "has one section per element in the order asset, liability, equity, income, expense" $ do
            s <- bookCreated
            map sectionElement (chartView (bookChart s)) `shouldBe` [Asset, Liability, Equity, Income, Expense]
        it "lists each account under its parent, deeper by one level, in code order" $ do
            s <- bookCreated
            case chartView (bookChart s) of
                assets : _ -> do
                    let
                        rows = [(chartCode r, chartDepth r) | r <- codesOf assets]
                    take 5 rows `shouldBe` [("1", 0), ("10", 1), ("101", 2), ("1011", 3), ("1012", 3)]
                    -- 親子の順でも、同じ親の子はコード順
                    let
                        level2 = [c | (c, 2) <- rows]
                    level2 `shouldBe` sort level2
                [] -> expectationFailure "no sections"
        it "marks summary accounts and postable accounts (A3)" $ do
            s <- bookCreated
            let
                kinds = [(chartCode r, chartKind r) | sec <- chartView (bookChart s), r <- sectionRows sec]
            lookup "10" kinds `shouldBe` Just SummaryAccount
            lookup "1011" kinds `shouldSatisfy` \case
                Just (PostableAccount _) -> True
                _ -> False
        it "lists every account of the chart exactly once" $ do
            s <- bookCreated
            let
                codes = [chartCode r | sec <- chartView (bookChart s), r <- sectionRows sec]
            sort codes `shouldBe` sort (map code (findAllAccounts (bookChart s)))

    describe "officeView・counterpartyView" $ do
        it "lists the first office as the open primary office" $ do
            s <- bookCreated
            case officeView (bookOffices s) of
                [office] -> do
                    officePrimary office `shouldBe` True
                    officeClosedOn office `shouldBe` Nothing
                other -> expectationFailure ("expected one office, got " <> show other)
        it "has no counterparties in a new book" $ do
            s <- bookCreated
            counterpartyView (bookCounterparties s) `shouldBe` []

    describe "FR-MST-007 AC-098 入力欄の候補" $ do
        it "suggests postable accounts whose code starts with what was typed, in code order" $ do
            s <- populated
            codesIn (suggestAccounts "101" (bookChart s)) `shouldBe` ["1011", "1012"]
        it "also matches the start of the name" $ do
            s <- populated
            codesIn (suggestAccounts "現" (bookChart s)) `shouldBe` ["1011"]
        it "never suggests summary accounts, sub-accounts or accounts no longer in use" $ do
            s <- populated
            let
                all' = suggestAccounts mempty (bookChart s)
            all' `shouldSatisfy` (not . null)
            map chartKind all' `shouldSatisfy` all (\case PostableAccount _ -> True; _ -> False)
            codesIn all' `shouldSatisfy` notElem "5199"
            codesIn all' `shouldSatisfy` notElem "01"
        it "suggests only summary accounts as parents" $ do
            s <- populated
            codesIn (suggestParents "5" (bookChart s)) `shouldBe` ["5", "50", "51", "52", "53"]
        it "suggests counterparties in use by the start of the name or the reading" $ do
            s <- populated
            map counterpartyRowName (suggestCounterparties "トウ" (bookCounterparties s)) `shouldBe` ["東京商事"]
            map counterpartyRowName (suggestCounterparties "東" (bookCounterparties s)) `shouldBe` ["東京商事"]
            map counterpartyRowName (suggestCounterparties "大阪" (bookCounterparties s)) `shouldBe` []
        it "suggests open offices" $ do
            s <- populated
            length (suggestOffices mempty (bookOffices s)) `shouldBe` 1

    describe "FR-MST-007 編集に使う項目" $
        it "keeps the account a sub-account belongs to" $ do
            s <- populated
            [chartOwner r | sec <- chartView (bookChart s), r <- sectionRows sec, chartKind r == SubaccountRow]
                `shouldBe` [Just "1012"]

    describe "FR-MST-005 journalTemplateView・suggestJournalTemplates" $ do
        it "lists templates with their lines resolved to account codes" $ do
            (s, _) <- withTemplate
            case journalTemplateView (bookChart s) (bookJournalTemplates s) of
                [row] -> do
                    journalTemplateRowName row `shouldBe` "消耗品の購入"
                    journalTemplateRowActive row `shouldBe` True
                    map templateLineAccountCode (journalTemplateRowLines row)
                        `shouldBe` ["5110", "1012"]
                    map templateLineAmount (journalTemplateRowLines row) `shouldBe` [Nothing, Nothing]
                other -> expectationFailure ("expected one template, got " <> show (length other))
        it "suggests active templates by the start of the name or a search term" $ do
            (s, _) <- withTemplate
            map
                journalTemplateRowName
                (suggestJournalTemplates "消耗" (bookChart s) (bookJournalTemplates s))
                `shouldBe` ["消耗品の購入"]
            suggestJournalTemplates "家賃" (bookChart s) (bookJournalTemplates s) `shouldBe` []
        it "has no templates in a new book" $ do
            s <- bookCreated
            journalTemplateView (bookChart s) (bookJournalTemplates s) `shouldBe` []
    describe "FR-HIS-012 FR-MST-006 chartViewWithBalances：基準日の残高" $ do
        it "基準日より後に取り消した仕訳も、基準日の補助科目の残高に入れる" $ do
            let
                bank = mkId 731001
                savings = mkId 731009
                equity = mkId 731002
                paidIn = JournalPosted (mkId 731101) mempty
                opened =
                    stateOf $
                        accountEvents 731001 "1012" "普通預金" Asset False
                            <> accountEvents 731002 "3001" "元入金" Equity False
                withSub =
                    foldl'
                        applyEvent
                        opened
                        [ AccountEvent event
                        | Right event <-
                            [ Account.decide
                                (const (Account.AccountUsage True False))
                                (Account.AddSubaccount bank savings "01" "みどり銀行")
                                (bookChart opened)
                            ]
                        ]
                line account sub side = LineInput account sub side (pos 5000) Nothing Nothing Nothing Nothing emptyLineTags
            entry <-
                expectRight "entry" $
                    createDraftEntry
                        (mkId 731101)
                        DraftInput {
                            diKind = Regular
                            , diDate = day 2027 1 10
                            , diDescription = "元入れ"
                            , diLines = [line bank (Just savings) Debit, line equity Nothing Credit]
                            , diOrigin = Manual why
                            , diPostingKey = Nothing
                            , diReversal = Nothing
                            }
            let
                posted = foldl' applyEvent withSub [JournalEvent (JournalDrafted entry), JournalEvent paidIn]
            standing <- expectJust "posted entry" (findEntry (mkId 731101) (bookLedger posted))
            reversal <-
                expectRight "reversal" (reverseEntry lineTags (mkId 731102) (day 2027 2 10) why standing)
            let
                state =
                    foldl'
                        applyEvent
                        posted
                        [JournalEvent (JournalDrafted reversal), JournalEvent (JournalPosted (mkId 731102) mempty)]
                balancesOn date =
                    [ (chartCode row, chartBalance row)
                    | section <- chartViewWithBalances date state
                    , row <- sectionRows section
                    , chartCode row `elem` ["1012", "01"]
                    ]
            balancesOn (day 2027 1 31) `shouldBe` [("1012", 5000), ("01", 5000)]
            balancesOn (day 2027 2 28) `shouldBe` [("1012", 0), ("01", 0)]
