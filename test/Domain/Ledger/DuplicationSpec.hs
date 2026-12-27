-- | 二重の記帳の疑いがある仕訳の点検と、別の取引だという確認（設計書 6.8.3、7 章 CHK-JNL-02）。
module Domain.Ledger.DuplicationSpec (spec) where

import Data.Text (Text)
import Test.Hspec

import Domain.Book.Account (Side (..))
import Domain.Ledger.Journal
import Domain.Shared.Id (Id, Kind (KJournal))
import Support.Fixtures
import Support.LedgerFixtures


suspected :: LedgerState -> [[Id 'KJournal]]
suspected ledger = findPossibleDuplicates ledger (findActiveEntries ledger)


-- | @owl add@ で記録した取引のように、判断から作った仕訳。
recorded :: Int -> DraftInput -> DraftInput
recorded n d =
    d {
        diOrigin = FromDecisions (pure (decisionId n))
        , diPostingKey = Just (decisionPostingKey (decisionId n))
        }


-- | 償却のように、何の・いつの分かが決まる仕訳。
keyed :: Int -> Text -> [JournalCommand]
keyed n key = posted (eid n) (fromDecision n key purchase)


separate :: [Int] -> JournalCommand
separate entries = Distinguish (map eid entries) why


spec :: Spec
spec = do
    describe "CHK-JNL-02 FR-JNL-013 二重の記帳の疑い" do
        it "lists two recorded transactions with the same date and lines" $
            suspected (given (posted (eid 1) (recorded 1 purchase) <> posted (eid 2) (recorded 2 purchase)))
                `shouldBe` [[eid 1, eid 2]]
        it "lists a manual entry that repeats a recorded transaction, and one that repeats a scheduled one" do
            suspected (given (posted (eid 1) purchase <> posted (eid 2) (recorded 2 purchase)))
                `shouldBe` [[eid 1, eid 2]]
            suspected (given (posted (eid 1) purchase <> keyed 2 "adj:dep:pc:2027-02"))
                `shouldBe` [[eid 1, eid 2]]
        it "does not suspect entries whose keys say what and when they are for" $
            suspected (given (keyed 1 "adj:dep:pc-1:2027-02" <> keyed 2 "adj:dep:pc-2:2027-02")) `shouldBe` []
        it "does not suspect another date or another amount" do
            suspected
                ( given
                    ( posted (eid 1) (recorded 1 purchase)
                        <> posted (eid 2) (recorded 2 purchase {diDate = day 2027 2 11})
                    )
                )
                `shouldBe` []
            suspected
                ( given
                    ( posted (eid 1) (recorded 1 purchase)
                        <> posted
                            (eid 2)
                            (recorded 2 purchase {diLines = [line equipment Debit 999999, line payable Credit 999999]})
                    )
                )
                `shouldBe` []
        it "does not suspect a draft, nor an entry whose double was reversed" do
            let
                twice = posted (eid 1) (recorded 1 purchase) <> posted (eid 2) (recorded 2 purchase)
            suspected
                (given (posted (eid 1) (recorded 1 purchase) <> [CreateDraft (eid 2) (recorded 2 purchase)]))
                `shouldBe` []
            suspected (given (twice <> [Reverse (eid 2) (eid 3) (day 2027 2 20) why])) `shouldBe` []
    describe "FR-JNL-013 別の取引だという確認" do
        it "clears the pair, whichever is named first" do
            let
                twice = posted (eid 1) (recorded 1 purchase) <> posted (eid 2) (recorded 2 purchase)
            suspected (given (twice <> [separate [1, 2]])) `shouldBe` []
            suspected (given (twice <> [separate [2, 1]])) `shouldBe` []
        it "keeps a third look-alike in question until it is compared with both" do
            let
                thrice = foldMap (\n -> posted (eid n) (recorded n purchase)) [1, 2, 3]
            suspected (given (thrice <> [separate [1, 2]])) `shouldBe` [[eid 1, eid 2, eid 3]]
            suspected (given (thrice <> [separate [1, 2], separate [1, 3]])) `shouldBe` [[eid 2, eid 3]]
            suspected (given (thrice <> [separate [1, 2, 3]])) `shouldBe` []
        it "is recorded when a manual entry is posted as separate, so that it is not asked again" $
            suspected
                (given (posted (eid 1) purchase <> [CreateDraft (eid 2) purchase, Post (eid 2) [(eid 1, why)]]))
                `shouldBe` []
        it "records only the pairs not yet compared, and refuses when none is left" do
            let
                ledger = given (foldMap (\n -> posted (eid n) (recorded n purchase)) [1, 2, 3] <> [separate [1, 2]])
            whenRun ledger (separate [1, 2, 3])
                `shouldBe` Right
                    [EntriesDistinguished (eid 1) (pure (eid 3)) why, EntriesDistinguished (eid 2) (pure (eid 3)) why]
            whenRun ledger (separate [2, 1]) `shouldRejectWith` AlreadyDistinguished [eid 2, eid 1]
        it
            "refuses entries that do not look alike, a single entry, a draft, a reversed entry and an unknown one"
            do
                let
                    ledger =
                        given
                            ( posted (eid 1) (recorded 1 purchase)
                                <> posted (eid 2) (recorded 2 purchase {diDate = day 2027 2 11})
                                <> [CreateDraft (eid 3) (recorded 3 purchase)]
                                <> posted (eid 4) (recorded 4 purchase)
                                <> [Reverse (eid 4) (eid 5) (day 2027 2 20) why]
                            )
                    refused entries = whenRun ledger (separate entries) `shouldRejectWith` NotPossibleDuplicates (map eid entries)
                refused [1, 2]
                refused [1]
                refused [1, 1]
                refused [1, 3]
                refused [1, 4]
                whenRun ledger (separate [1, 9]) `shouldRejectWith` EntryNotFound (eid 9)
