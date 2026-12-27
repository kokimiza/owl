-- | プレゼンター：仕訳の一覧の行（FR-TRC-001, FR-COR-001）。
module Interface.Presenter.Journal.JournalListSpec (spec) where

import Data.List (unsnoc)
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Data.Text qualified as T

import Application.Command.Env (Committed (..))
import Application.Command.Journal.ReverseJournal (reverseJournal)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Journal.ReverseJournal
import Application.Port.Resolve.Reference (displayEntryIn, resolveEntry)
import Application.Port.Transaction.RecordTransaction
import Domain.Book (bookLedger)
import Domain.Book.Account (AccountType (..), Side (..))
import Domain.LegalRule (ruleRef)
import Domain.Management.Tags
    ( AppliedRate (..)
    , LineTags (..)
    , LineTax (..)
    , RateBasis (..)
    , TaxTreatment (..)
    , emptyLineTags
    )
import Interface.Catalog.Journal.JournalList (taxText)
import Interface.Catalog.Language (Language (..))
import Interface.Presenter.Journal.JournalList
import Support.AppFixtures
import Support.Fixtures (mkId)
import Support.ManagementFixtures (accountEvents, postedEntryEvents, stateOf)
import Support.Rules (bundledRule)


spec :: Spec
spec = describe "journalRows" $ do
    it "仕訳帳は日付・借方科目と金額・貸方科目と金額・取引先・摘要・税区分・証憑・状態を示し、IDは詳細へ回す" $ do
        c <- expectCommitted . (\s -> recordTransaction (envOn 2) s purchase) =<< bookCreated
        case journalRows Japanese "" (committedState c) of
            [row] -> do
                rowCells row
                    `shouldBe` [ "2027-02-10"
                               , "工具器具備品"
                               , "100,000"
                               , "未払金"
                               , "100,000"
                               , "機材商事"
                               , "機材の購入"
                               , "未設定"
                               , "なし"
                               , "確定"
                               ]
                rowDetail row `shouldSatisfy` any (T.isInfixOf (responseEntry (committedResponse c)))
                -- 明細行は貸借・科目・金額・税区分・税額・部門・取引先・支払期日の順に読める
                rowDetail row
                    `shouldSatisfy` any
                        (T.isInfixOf "借方　")
                rowDetail row
                    `shouldSatisfy` any
                        ( \line ->
                            T.isInfixOf "100,000 円" line
                                && T.isInfixOf "税額 0 円" line
                                && T.isInfixOf "機材商事" line
                        )
            rows -> expectationFailure ("expected one row, got " <> show rows)
    it "税区分は課税明細を代表にし、対象外の明細に税込・税抜を付けない" $ do
        taxText Japanese (Just (LineTax NotSubjectToTax Nothing True Nothing)) `shouldBe` "対象外"
        taxText Japanese (Just (LineTax NonTaxable Nothing False Nothing)) `shouldBe` "非課税"
    it
        "FR-TAX-002 names the rate used and says when it was given for the line, not taken from the rule of the day"
        $ do
            rule <- bundledRule "consumption-tax.rate.reduced-food" 2
            let
                food rate basis = taxText Japanese (Just (LineTax ReducedFood (Just (AppliedRate rate basis)) True Nothing))
            food (1 / 100) (RateByRule (ruleRef rule)) `shouldBe` "課税1%（軽減・飲食料品）（税込）"
            food (8 / 100) RateStated `shouldBe` "課税8%（軽減・飲食料品）（税率は指定）（税込）"
            let
                cash = mkId 724001
                sales = mkId 724002
                state =
                    stateOf $
                        accountEvents 724001 "1011" "現金" Asset False
                            <> accountEvents 724002 "4001" "売上高" Income False
                            <> postedEntryEvents
                                724101
                                (fromGregorian 2026 1 5)
                                "売上入金"
                                [
                                    ( cash
                                    , Debit
                                    , 20000
                                    , emptyLineTags {tagTax = Just (LineTax NotSubjectToTax Nothing True Nothing)}
                                    )
                                ,
                                    ( sales
                                    , Credit
                                    , 20000
                                    , emptyLineTags {
                                        tagTax = Just (LineTax StandardRated (Just (AppliedRate (1 / 10) RateStated)) True Nothing)
                                        }
                                    )
                                ]
            case journalRows Japanese "" state of
                [row] -> do
                    rowCells row `shouldSatisfy` elem "課税10%（税率は指定）（税込）"
                    rowDetail row `shouldSatisfy` any (T.isInfixOf "現金　20,000 円　対象外　税額 0 円")
                    rowDetail row `shouldSatisfy` any (T.isInfixOf "売上高　20,000 円　課税10%（税率は指定）（税込）　税額 1,818 円")
                rows -> expectationFailure ("expected one row, got " <> show rows)
    it "絞り込みと件数・合計・単位を示す" $ do
        c <- expectCommitted . (\s -> recordTransaction (envOn 2) s purchase) =<< bookCreated
        let
            screen = presentJournal Japanese (Just "shop") "未払" (committedState c)
            miss = presentJournal Japanese Nothing "存在しない" (committedState c)
        length (screenRows screen) `shouldBe` 1
        screenSummary screen `shouldSatisfy` T.isInfixOf "1 件"
        screenSummary screen `shouldSatisfy` T.isInfixOf "円"
        screenHeader screen `shouldSatisfy` (not . null)
        screenRows miss `shouldBe` []
    it "AC-033 FR-COR-001 shows which entry reversed which" $ do
        p <- expectCommitted . (\s -> recordTransaction (envOn 2) s purchase) =<< bookCreated
        r <-
            expectCommitted
                ( reverseJournal
                    (envOn 3)
                    (committedState p)
                    (ReverseJournalRequest (responseEntry (committedResponse p)) (fromGregorian 2027 2 11) "誤り" False)
                )
        originalId <-
            expectResolved (resolveEntry (bookLedger (committedState p)) (responseEntry (committedResponse p)))
        let
            ledger = bookLedger (committedState r)
            rows = journalRows English "" (committedState r)
            reversal = responseReversal (committedResponse r)
            -- 後の記録と短縮 ID が衝突し得るので、最終状態での表示形式と比べる
            original = displayEntryIn ledger originalId
        map rowRef rows `shouldBe` [original, reversal]
        concatMap rowDetail rows `shouldSatisfy` any (T.isInfixOf "reversed by")
    it "UX-019 shows the status in Japanese when chosen" $ do
        c <- expectCommitted . (\s -> recordTransaction (envOn 2) s purchase) =<< bookCreated
        map (lastCell . rowCells) (journalRows Japanese "" (committedState c)) `shouldBe` ["確定"]
    it "titles the screen with the book's name and speaks the chosen language" $ do
        c <- expectCommitted . (\s -> recordTransaction (envOn 2) s purchase) =<< bookCreated
        let
            screen = presentJournal Japanese (Just "shop") "" (committedState c)
        (screenTitle screen, length (screenRows screen)) `shouldBe` ("owl · shop", 1)
        screenHelp screen `shouldSatisfy` any (T.isInfixOf "設定")
        screenTitle (presentJournal English Nothing "" (committedState c)) `shouldBe` "owl"
    it "groups digits by thousands" $
        map groupDigits [0, 999, 1000, 100000, 1234567, 18446744073709551616]
            `shouldBe` ["0", "999", "1,000", "100,000", "1,234,567", "18,446,744,073,709,551,616"]
    where
        lastCell = maybe "" snd . unsnoc
