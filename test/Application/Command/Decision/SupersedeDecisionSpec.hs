-- | 確定済みの会計判断の置換え（FR-DEC-006）。
module Application.Command.Decision.SupersedeDecisionSpec (spec) where

import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Test.Hspec

import Application.Command.Decision.RecordDecision (recordDecision)
import Application.Command.Decision.SupersedeDecision
import Application.Command.Env
import Application.Command.Error (AppError (..))
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Decision.RecordDecision
import Application.Port.Decision.SupersedeDecision
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Input
    ( AmendsRequest (..)
    , ChangeRequest (..)
    , DecisionRequest (..)
    , JournalRequest (..)
    , LineRequest (..)
    , OutcomeRequest (..)
    )
import Application.Port.Resolve.Reference
import Application.Port.Transaction.RecordTransaction (RecordTransactionResponse (..))
import Domain.Book
import Domain.Book.Account (Side (..))
import Domain.Policy (Treatment (..))
import Domain.Shared.Change (ChangeCategory (..))
import Domain.Shared.Check (Finding (..), checkFindings, checkId)
import Domain.Shared.Ref (EntityRef (..))
import Support.AppFixtures

import Domain.Decision qualified as Decision


expensed :: Text -> DecisionRequest
expensed fact =
    (capitalize fact) {
        drTreatment = Expense
        , drOutcome =
            PostLines
                ( LineRequest "5110" Debit 100000 Nothing Nothing Nothing Nothing Nothing []
                    :| [LineRequest "2012" Credit 100000 Nothing Nothing Nothing Nothing Nothing []]
                )
        , drReason = Just "少額のため費用処理"
        , drChange = Just ChangeNone
        , drPeriodEffects = []
        , drImpracticable = Nothing
        }


spec :: Spec
spec = describe "supersedeDecision" $ do
    it "FR-DEC-006 confirms a new decision and keeps the old one as superseded by it" $ do
        s <- bookCreated
        p <- expectCommitted (recordTransaction (envOn 2) s purchase)
        let
            earlier = committedState p
            response = committedResponse p
        old <- expectResolved (resolveDecision (bookDecisions earlier) (responseDecision response))
        c <-
            expectCommitted
                ( supersedeDecision
                    (envOn 3)
                    earlier
                    ( SupersedeDecisionRequest
                        (responseDecision response)
                        (expensed (responseFact response))
                        "判断の誤り"
                        (Just (JournalRequest "機材の購入（費用処理）" False Nothing))
                    )
                )
        let
            later = committedState c
        new <-
            expectResolved
                (resolveDecision (bookDecisions later) (responseSupersedingDecision (committedResponse c)))
        (Decision.decisionStatus <$> Decision.findDecision new (bookDecisions later))
            `shouldBe` Just Decision.Confirmed
        (Decision.decisionStatus <$> Decision.findDecision old (bookDecisions later))
            `shouldSatisfy` \case Just (Decision.Superseded by _) -> by == new; _ -> False
        responseSupersedingEntry (committedResponse c) `shouldSatisfy` (/= Nothing)
    it
        "CHK-DEC-02 FR-DEC-010 warns while an amending entry still rests on a decision that was superseded"
        $ for_ [CorrectEntry, AdjustEntry]
        $ \how -> do
            s <- bookCreated
            p <- expectCommitted (recordTransaction (envOn 2) s purchase)
            let
                earlier = committedState p
                response = committedResponse p
                fact = responseFact response
                stale =
                    concatMap (\c -> [ref | Finding refs <- checkFindings c, ref <- refs])
                        . filter ((== "CHK-DEC-02") . checkId)
                        . checkBook emptyCheckInputs
            original <- pure (responseEntry response)
            amended <-
                expectCommitted
                    ( recordDecision
                        (envOn 3)
                        earlier
                        ( RecordDecisionRequest
                            (expensed fact) {
                                drOutcome =
                                    AmendLines
                                        (how original)
                                        ( LineRequest "1111" Debit 80000 Nothing Nothing Nothing Nothing Nothing []
                                            :| [LineRequest "2012" Credit 80000 Nothing Nothing Nothing Nothing Nothing []]
                                        )
                                }
                            (Just (JournalRequest "取得原価の訂正" True Nothing))
                        )
                    )
            let
                amending = committedState amended
                decision = responseRecordedDecision (committedResponse amended)
            amendingDecision <- expectResolved (resolveDecision (bookDecisions amending) decision)
            stale amending `shouldBe` []
            superseded <-
                expectCommitted
                    ( supersedeDecision
                        (envOn 4)
                        amending
                        ( SupersedeDecisionRequest
                            decision
                            (expensed fact)
                            "判断の誤り"
                            (Just (JournalRequest "機材の購入（費用処理）" False Nothing))
                        )
                    )
            stale (committedState superseded) `shouldBe` [RefDecision amendingDecision]
    it "rejects superseding a proposal through the domain" $ do
        (s, fact, d) <- proposed
        supersedeDecision
            (envOn 4)
            s
            ( SupersedeDecisionRequest
                (displayDecisionIn (bookDecisions s) d)
                (expensed (displayFactIn (bookFacts s) fact))
                "誤り"
                Nothing
            )
            `shouldSatisfy` isRejected
    it "rejects an empty reason before reaching the domain" $ do
        (s, fact, d) <- proposed
        requestErrors
            ( supersedeDecision
                (envOn 4)
                s
                ( SupersedeDecisionRequest
                    (displayDecisionIn (bookDecisions s) d)
                    (expensed (displayFactIn (bookFacts s) fact))
                    ""
                    Nothing
                )
            )
            `shouldBe` [EmptyReason "reason"]
    it "C1 AC-068 rejects a supersession without a change category and records the chosen one" $ do
        s <- bookCreated
        p <- expectCommitted (recordTransaction (envOn 2) s purchase)
        let
            earlier = committedState p
            response = committedResponse p
            supersede change =
                supersedeDecision
                    (envOn 3)
                    earlier
                    ( SupersedeDecisionRequest
                        (responseDecision response)
                        (expensed (responseFact response)) {drChange = change}
                        "判断の誤り"
                        (Just (JournalRequest "機材の購入（費用処理）" False Nothing))
                    )
        supersede Nothing `shouldBe` Left (Rejected [BookDecisionError Decision.ChangeCategoryRequired])
        supersede (Just ChangeEstimate)
            `shouldBe` Left (Rejected [BookDecisionError (Decision.EstimateChangeOnKind Decision.Recognition)])
        c' <- expectCommitted (supersede (Just ChangePresentation))
        new <-
            expectResolved
                ( resolveDecision
                    (bookDecisions (committedState c'))
                    (responseSupersedingDecision (committedResponse c'))
                )
        (Decision.decisionChange <$> Decision.findDecision new (bookDecisions (committedState c')))
            `shouldBe` Just (Just PresentationChange)
