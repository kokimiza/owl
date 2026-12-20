-- | プレゼンター：仕訳の一覧の行（FR-TRC-001, FR-COR-001）。
module Interface.Presenter.Journal.JournalListSpec (spec) where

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
import Interface.Catalog.Language (Language (..))
import Interface.Presenter.Journal.JournalList
import Support.AppFixtures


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
    it "FR-COR-001 shows which entry reversed which" $ do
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
        screenHelp screen `shouldSatisfy` T.isInfixOf "設定"
        screenTitle (presentJournal English Nothing "" (committedState c)) `shouldBe` "owl"
    it "groups digits by thousands" $
        map groupDigits [0, 999, 1000, 100000, 1234567, 18446744073709551616]
            `shouldBe` ["0", "999", "1,000", "100,000", "1,234,567", "18,446,744,073,709,551,616"]
    where
        lastCell = \case
            [] -> ""
            cells -> last cells
