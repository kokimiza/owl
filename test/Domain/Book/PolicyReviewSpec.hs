-- | 後から採用した方針の適用期間に残る、前の方針で行った確定済みの判断の点検（設計書 6.6、7 章 CHK-POL-02）。
module Domain.Book.PolicyReviewSpec (spec) where

import Data.Foldable (maximumBy)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Ord (comparing)
import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian)
import Data.Word (Word64)
import Test.Hspec

import Application.Command.Asset.ReviseEstimate (reviseEstimate)
import Application.Command.Asset.RunDepreciation (runDepreciation)
import Application.Command.Decision.ConfirmDecision (confirmDecision)
import Application.Command.Decision.RecordDecision (recordDecision)
import Application.Command.Decision.SupersedeDecision (supersedeDecision)
import Application.Command.Env
import Application.Command.Journal.DiscardDraftJournal (discardDraftJournal)
import Application.Command.Journal.PostJournal (postJournal)
import Application.Command.Journal.ReverseJournal (reverseJournal)
import Application.Command.Policy.AdoptPolicyVersion (adoptPolicyVersion)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Asset.ReviseEstimate (ReviseEstimateRequest (..))
import Application.Port.Asset.RunDepreciation (RunDepreciationRequest (..))
import Application.Port.Decision.ConfirmDecision (ConfirmDecisionRequest (..))
import Application.Port.Decision.RecordDecision
import Application.Port.Decision.SupersedeDecision (SupersedeDecisionRequest (..))
import Application.Port.Journal.DiscardDraftJournal (DiscardDraftJournalRequest (..))
import Application.Port.Journal.PostJournal (PostJournalRequest (..))
import Application.Port.Journal.ReverseJournal (ReverseJournalRequest (..))
import Application.Port.Policy.AdoptPolicyVersion
import Application.Port.Resolve.Input
    ( ChangeRequest (..)
    , DecisionRequest (..)
    , EstimateRequest (..)
    , JournalRequest (..)
    , LineRequest (..)
    , OutcomeRequest (..)
    )
import Application.Port.Resolve.Reference
    ( displayDecisionIn
    , displayFactIn
    , displayResourceIn
    , resolveDecision
    )
import Application.Port.Transaction.RecordTransaction
import Domain.Book
import Domain.Book.Account (Side (..))
import Domain.Book.PolicyReview (judgementsUnderReplacedPolicy)
import Domain.Decision (DecisionId)
import Domain.Fact (InitialFactStatus (..))
import Domain.Policy (Treatment (..))
import Domain.Shared.Check (CheckStatus (..), Finding (..), checkFindings, checkId, checkStatus)
import Domain.Shared.Ref (EntityRef (..))
import Support.AppFixtures

import Domain.Asset qualified as Asset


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
spec = describe "CHK-POL-02 FR-POL-004 前の方針で行った、確定済みの判断" $ do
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
    it "確定した判断なら、仕訳が下書きのうちも、転記した後も挙げる" $ do
        (s, response) <- purchased False
        changed <- adopted 3 (fromGregorian 2027 2 1) s
        changed `asksToReview` responseDecision response
        c <-
            expectCommitted
                (postJournal (envOn 4) changed (PostJournalRequest (responseEntry response) [] Nothing))
        committedState c `asksToReview` responseDecision response
    it "仕訳の下書きを破棄した判断は挙げない" $ do
        (s, response) <- purchased False
        changed <- adopted 3 (fromGregorian 2027 2 1) s
        c <-
            expectCommitted
                (discardDraftJournal (envOn 4) changed (DiscardDraftJournalRequest (responseEntry response)))
        review (committedState c) `shouldBe` [(Passed, [])]
    it "仕訳にしないと決めた判断も、適用開始日の当日から挙げる" $ do
        (s, fact) <- recordedFact 2 AsConfirmed =<< bookCreated
        c <-
            expectCommitted
                ( recordDecision
                    (envOn 3)
                    s
                    ( RecordDecisionRequest
                        (capitalize (displayFactIn (bookFacts s) fact)) {
                            drTreatment = NoEntry
                            , drOutcome = NoPostingBecause (Just "事業用でない")
                            }
                        Nothing
                    )
                )
        onTheDay <- adopted 4 (fromGregorian 2027 2 10) (committedState c)
        onTheDay `asksToReview` responseRecordedDecision (committedResponse c)
        onNextDay <- adopted 4 (fromGregorian 2027 2 11) (committedState c)
        review onNextDay `shouldBe` [(Passed, [])]
    it "提案のままの判断は挙げず、前の方針のままでは確定させない" $ do
        (s, _, decision) <- proposed
        changed <- adopted 4 (fromGregorian 2027 2 1) s
        review changed `shouldBe` [(Passed, [])]
        confirmDecision
            (envOn 5)
            changed
            ( ConfirmDecisionRequest
                (displayDecisionIn (bookDecisions changed) decision)
                (Just (JournalRequest "機材の購入" True Nothing))
            )
            `shouldSatisfy` isRejected
    it "FR-AST-006 仕訳のない見積りの判断を挙げ、見積りを改めれば挙げない" $ do
        a <- valued
        changed <- adopted 6 (fromGregorian 2027 2 10) (asState a)
        first <- estimateOf a changed
        fmap (elem (Finding [RefDecision first]) . snd) (review changed) `shouldBe` [True]
        february <-
            expectCommitted
                (runDepreciation (envOn 7) changed (RunDepreciationRequest "2027-02" (fromGregorian 2027 2 28) True))
        march <-
            expectCommitted
                ( runDepreciation
                    (envOn 8)
                    (committedState february)
                    (RunDepreciationRequest "2027-03" (fromGregorian 2027 3 31) True)
                )
        c <-
            expectCommitted
                ( reviseEstimate
                    (envOn 9)
                    (committedState march)
                    ( ReviseEstimateRequest
                        (displayResourceIn (bookAssets changed) (asResource a))
                        (fromGregorian 2027 4 1)
                        (EstimateRequest 36 0)
                        "方針の変更"
                    )
                )
        renewed <- estimateOf a (committedState c)
        renewed `shouldNotBe` first
        fmap (elem (Finding [RefDecision first]) . snd) (review (committedState c)) `shouldBe` [False]
        fmap (elem (Finding [RefDecision renewed]) . snd) (review (committedState c)) `shouldBe` [False]
    it "FR-CHG-002 確定した評価は判断した日で比べて挙げ、提案のままの評価は挙げない" $ do
        (s, i) <- confirmedAssessment
        onTheDay <- adopted 6 (fromGregorian 2027 3 1) s
        review onTheDay `shouldBe` [(Warning, [Finding [RefAssessment i]])]
        onNextDay <- adopted 6 (fromGregorian 2027 3 2) s
        review onNextDay `shouldBe` [(Passed, [])]
        (draft, _) <- proposedAssessment
        unconfirmed <- adopted 6 (fromGregorian 2027 3 1) draft
        review unconfirmed `shouldBe` [(Passed, [])]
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
    it "FR-CLS-002 締める期間の末日までの判断だけを挙げる" $ do
        (s, _) <- purchased True
        changed <- adopted 3 (fromGregorian 2027 2 1) s
        let
            through day =
                length
                    ( judgementsUnderReplacedPolicy
                        day
                        (bookPolicies changed)
                        (bookLedger changed)
                        (bookDecisions changed)
                        (bookAssessments changed)
                    )
        (through (fromGregorian 2027 2 9), through (fromGregorian 2027 2 10)) `shouldBe` (0, 1)
    it "判断がまだない帳簿では、点検の対象がない" $ do
        s <- bookCreated
        review s `shouldBe` [(NotApplicable, [])]


-- | 今の見積りを決めた判断。
estimateOf :: AssetScenario -> BookState -> IO DecisionId
estimateOf a state = case Asset.valuationEstimates <$> Asset.findValuation (asResource a) (bookAssets state) of
    Just versions@(_ : _) -> pure (Asset.estimateDecision (maximumBy (comparing Asset.estimateEffectiveFrom) versions))
    _ -> fail "expected an estimate"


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
