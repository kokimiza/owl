-- | 後から採用した方針の適用期間に残る、前の方針で判断した転記の点検（設計書 6.6、7 章 CHK-POL-02）。
module Domain.Decision.PolicyReviewSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian)
import Data.Word (Word64)
import Test.Hspec

import Application.Command.Decision.SupersedeDecision (supersedeDecision)
import Application.Command.Env
import Application.Command.Journal.PostJournal (postJournal)
import Application.Command.Journal.ReverseJournal (reverseJournal)
import Application.Command.Policy.AdoptPolicyVersion (adoptPolicyVersion)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Decision.SupersedeDecision (SupersedeDecisionRequest (..))
import Application.Port.Journal.PostJournal (PostJournalRequest (..))
import Application.Port.Journal.ReverseJournal (ReverseJournalRequest (..))
import Application.Port.Policy.AdoptPolicyVersion
import Application.Port.Resolve.Input
    ( ChangeRequest (..)
    , DecisionRequest (..)
    , JournalRequest (..)
    , LineRequest (..)
    , OutcomeRequest (..)
    )
import Application.Port.Resolve.Reference (resolveDecision)
import Application.Port.Transaction.RecordTransaction
import Domain.Book
import Domain.Book.Account (Side (..))
import Domain.Policy (Treatment (..))
import Domain.Shared.Check (CheckStatus (..), Finding (..), checkFindings, checkId, checkStatus)
import Domain.Shared.Ref (EntityRef (..))
import Support.AppFixtures


-- | 資産に計上する基準額を、この日から引き上げる。
raisedFrom :: Day -> AdoptPolicyVersionRequest
raisedFrom day = AdoptPolicyVersionRequest Prospective day Nothing (Just 200000) "資産計上基準の見直し"


adopted :: Word64 -> Day -> BookState -> IO BookState
adopted n day state = committedState <$> expectCommitted (adoptPolicyVersion (envOn n) state (raisedFrom day))


-- | 2027-02-10 の購入を記録した帳簿と、その応答。
purchased :: Bool -> IO (BookState, RecordTransactionResponse)
purchased post = do
    s <- bookCreated
    c <- expectCommitted (recordTransaction (envOn 2) s purchase {rtPost = post})
    pure (committedState c, committedResponse c)


review :: BookState -> [(CheckStatus, [Finding])]
review state =
    [ (checkStatus c, checkFindings c)
    | c <- checkBook emptyCheckInputs state
    , checkId c == "CHK-POL-02"
    ]


asksToReview :: BookState -> Text -> Expectation
asksToReview state decision = do
    i <- expectResolved (resolveDecision (bookDecisions state) decision)
    review state `shouldBe` [(Warning, [Finding [RefDecision i]])]


spec :: Spec
spec = describe "CHK-POL-02 FR-POL-004 前の方針で判断した転記" $ do
    it "後から採用した方針の適用開始日が転記より前なら、採用を受け入れて判断を要確認に挙げる" $ do
        (s, response) <- purchased True
        changed <- adopted 3 (fromGregorian 2027 2 1) s
        changed `asksToReview` responseDecision response
    it "適用開始日の当日の転記を挙げ、前日の転記は挙げない" $ do
        (s, response) <- purchased True
        onTheDay <- adopted 3 (fromGregorian 2027 2 10) s
        onTheDay `asksToReview` responseDecision response
        onNextDay <- adopted 3 (fromGregorian 2027 2 11) s
        review onNextDay `shouldBe` [(Passed, [])]
    it "新しい方針を採用した後に判断した転記は挙げない" $ do
        s <- bookCreated
        changed <- adopted 2 (fromGregorian 2027 2 1) s
        c <- expectCommitted (recordTransaction (envOn 3) changed purchase)
        review (committedState c) `shouldBe` [(Passed, [])]
    it "取り消した転記は挙げない" $ do
        (s, response) <- purchased True
        changed <- adopted 3 (fromGregorian 2027 2 1) s
        c <-
            expectCommitted
                ( reverseJournal
                    (envOn 4)
                    changed
                    (ReverseJournalRequest (responseEntry response) (fromGregorian 2027 2 10) "方針の変更" False)
                )
        review (committedState c) `shouldBe` [(Passed, [])]
    it "下書きのうちは挙げず、転記したら挙げる" $ do
        (s, response) <- purchased False
        changed <- adopted 3 (fromGregorian 2027 2 1) s
        review changed `shouldBe` [(Passed, [])]
        c <-
            expectCommitted (postJournal (envOn 4) changed (PostJournalRequest (responseEntry response) []))
        committedState c `asksToReview` responseDecision response
    it "新しい方針で判断し直せば挙げない" $ do
        (s, response) <- purchased True
        changed <- adopted 3 (fromGregorian 2027 2 1) s
        c <-
            expectCommitted
                ( supersedeDecision
                    (envOn 4)
                    changed
                    ( SupersedeDecisionRequest
                        (responseDecision response)
                        (expensed (responseFact response))
                        "方針の変更"
                        (Just (JournalRequest "機材の購入（費用処理）" True Nothing))
                    )
                )
        review (committedState c) `shouldBe` [(Passed, [])]
    it "判断がまだない帳簿では、点検の対象がない" $ do
        s <- bookCreated
        review s `shouldBe` [(NotApplicable, [])]


expensed :: Text -> DecisionRequest
expensed fact =
    (capitalize fact) {
        drTreatment = Expense
        , drOutcome =
            PostLines
                ( LineRequest "5110" Debit 100000 Nothing Nothing Nothing Nothing Nothing []
                    :| [LineRequest "2012" Credit 100000 Nothing Nothing Nothing Nothing Nothing []]
                )
        , drReason = Just "基準額に満たないため費用処理"
        , drChange = Just ChangeNone
        }
