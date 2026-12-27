-- | 日付と明細が同じ仕訳を、別の取引だと確かめる（FR-JNL-013、CHK-JNL-02）。
module Application.Command.Journal.DistinguishEntriesSpec (spec) where

import Data.Text (Text)
import Test.Hspec

import Application.Command.Closing.ClosePeriod (closePeriod)
import Application.Command.Env
import Application.Command.Error (AppError (..))
import Application.Command.Journal.DistinguishEntries
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Closing.ClosePeriod (ClosePeriodRequest (..))
import Application.Port.Journal.DistinguishEntries
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Reference (displayEntryIn)
import Domain.Book
import Domain.Closing (ClosingError (..))
import Domain.Ledger.Journal (entryId, findActiveEntries)
import Domain.Shared.Check (CheckStatus (..), checkFindings, checkId, checkStatus)
import Support.AppFixtures


-- | 同じ購入を二度記録した帳簿と、二つの仕訳の短縮 ID。
twice :: IO (BookState, [Text])
twice = do
    s <- bookCreated
    once <- expectCommitted (recordTransaction (envOn 2) s purchase)
    again <- expectCommitted (recordTransaction (envOn 3) (committedState once) purchase)
    let
        ledger = bookLedger (committedState again)
    pure (committedState again, map (displayEntryIn ledger . entryId) (findActiveEntries ledger))


listed :: BookState -> [(CheckStatus, Int)]
listed state =
    [ (checkStatus c, length (checkFindings c))
    | c <- checkBook emptyCheckInputs state
    , checkId c == "CHK-JNL-02"
    ]


-- | 締めが承認を求める検査。
asked :: BookState -> [Text]
asked state = case closePeriod (envOn 91) state (ClosePeriodRequest "2027-01" [] emptyCheckInputs) of
    Left (Rejected [BookClosingError (Unacknowledged checks)]) -> filter (== "CHK-JNL-02") (map checkId checks)
    _ -> []


spec :: Spec
spec = describe "distinguishEntries" do
    it "CHK-JNL-02 FR-JNL-013 warns about a purchase recorded twice until it is said to be separate" do
        (state, entries) <- twice
        listed state `shouldBe` [(Warning, 1)]
        done <-
            expectCommitted (distinguishEntries (envOn 4) state (DistinguishEntriesRequest entries "2 台購入した"))
        responseDistinguished (committedResponse done) `shouldBe` entries
        listed (committedState done) `shouldBe` [(Passed, 0)]
    it "does not apply to a book without entries" do
        s <- bookCreated
        listed s `shouldBe` [(NotApplicable, 0)]
    it "asks for a reason" do
        (state, entries) <- twice
        requestErrors (distinguishEntries (envOn 4) state (DistinguishEntriesRequest entries " "))
            `shouldBe` [EmptyReason "理由"]
    it "FR-CLS-003 leaves other months free to close" do
        (state, _) <- twice
        asked state `shouldBe` []
