-- | ラベルを付ける（FR-VER-001、設計書 6.14.1）。
module Application.Command.History.AttachLabelSpec (spec) where

import Test.Hspec

import Application.Command.Env (Committed (..))
import Application.Command.Error (AppError (..))
import Application.Command.History.AttachLabel
import Application.Port.History.AttachLabel
import Application.Port.Resolve.Error (RequestError (..))
import Domain.Book (BookError (..), bookHead, bookLabels, bookTransactionIds)
import Domain.Event (DomainEvent (..))
import Domain.Label (LabelError (..), LabelEvent (..), findLabel, mkLabelName)
import Domain.Shared.IdResolution (displayIdAmong)
import Support.AppFixtures (bookCreated, envOn, expectCommitted)
import Support.Fixtures (expectJust, expectRight)


spec :: Spec
spec = describe "FR-VER-001 attachLabel" do
    it "names the current tip by default and records the label as an event" $ do
        s <- bookCreated
        tip <- expectJust "the tip" (bookHead s)
        c <- expectCommitted (attachLabel (envOn 2) s (AttachLabelRequest "filed-2027" Nothing))
        name <- expectRight "a label name" (mkLabelName "filed-2027")
        findLabel name (bookLabels (committedState c)) `shouldBe` [tip]
        committedEvents c `shouldBe` pure (LabelEvent (LabelAttached name tip))
        committedResponse c
            `shouldBe` AttachLabelResponse "filed-2027" (displayIdAmong (bookTransactionIds (committedState c)) tip)
    it "names a Tx given by its short ID" $ do
        s <- bookCreated
        tip <- expectJust "the tip" (bookHead s)
        c <-
            expectCommitted
                ( attachLabel
                    (envOn 2)
                    s
                    (AttachLabelRequest "start" (Just (displayIdAmong (bookTransactionIds s) tip)))
                )
        name <- expectRight "a label name" (mkLabelName "start")
        findLabel name (bookLabels (committedState c)) `shouldBe` [tip]
    it "refuses a name already used, an invalid name and an unknown Tx, recording nothing" $ do
        s <- bookCreated
        c <- expectCommitted (attachLabel (envOn 2) s (AttachLabelRequest "filed-2027" Nothing))
        let
            s' = committedState c
        name <- expectRight "a label name" (mkLabelName "filed-2027")
        tip <- expectJust "the tip" (bookHead s)
        attachLabel (envOn 3) s' (AttachLabelRequest "filed-2027" Nothing)
            `shouldBe` Left (Rejected [BookLabelError (LabelTaken name [tip])])
        attachLabel (envOn 3) s' (AttachLabelRequest "two words" Nothing)
            `shouldBe` Left (Rejected [BookLabelError (LabelNameInvalid "two words")])
        attachLabel (envOn 3) s' (AttachLabelRequest "x" (Just "TX-ffffffff"))
            `shouldBe` Left (InvalidRequest [UnknownReference "TX-ffffffff"])
