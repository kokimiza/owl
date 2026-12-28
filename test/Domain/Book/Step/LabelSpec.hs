-- | 届いたラベルの記録（eyrie の設計書 8.4）。同じ名前が並行して別の記録に付いたら、どちらも残す。
module Domain.Book.Step.LabelSpec (spec) where

import Test.Hspec

import Domain.Book (BookError (..))
import Domain.Book.State (bookLabels)
import Domain.Book.Step
import Domain.Event
import Domain.Label (LabelError (..), LabelEvent (..), findLabel, mkLabelName)
import Support.AppFixtures (bookCreated)
import Support.Fixtures (expectRight, mkId)
import Support.Stepping


spec :: Spec
spec = describe "step for labels" $ do
    created <- runIO bookCreated
    name <- runIO (expectRight "a label name" (mkLabelName "filed-2027"))
    let
        empty' = nothingJudged {judgedBook = created}
        -- 記録 1 と 2 を当てた状態。ラベルの付け先は、この記録の識別子
        start = unwrap (put empty' (1, [], []) >>= \j -> put j (2, [1], []))
        attach tx = [LabelEvent (LabelAttached name tx)]
        labelsOf judged = findLabel name (bookLabels (judgedBook judged))

    it "FR-VER-001 accepts a label on a record the writer knew" $ do
        attached <- expectRight "attaching" (put start (3, [1, 2], attach (mkId 1)))
        labelsOf attached `shouldBe` [mkId 1]

    it "FR-VER-001 refuses a label on a record that is not in the book" $
        put start (3, [1, 2], attach (mkId 99))
            `shouldBe` Left (NotAllowed [BookLabelError (UnknownLabelTarget (mkId 99))])

    it "FR-VER-001 refuses a label on a record the writer did not know, whichever comes first" $ do
        let
            target judged = put judged (3, [1], [])
            label judged = put judged (4, [1], attach (mkId 3))
            unknown = Left (NotAllowed [BookLabelError (UnknownLabelTarget (mkId 3))])
        (target start >>= label) `shouldBe` unknown
        label start `shouldBe` unknown

    it "FR-VER-001 refuses it also when the same label is already attached" $ do
        attached <-
            expectRight "attaching" (put start (3, [1], []) >>= \j -> put j (4, [1, 3], attach (mkId 3)))
        put attached (5, [1], attach (mkId 3))
            `shouldBe` Left (NotAllowed [BookLabelError (UnknownLabelTarget (mkId 3))])

    it "FR-VER-001 keeps both when the same name is attached in parallel to different records" $ do
        oneWay <-
            expectRight
                "one way"
                (put start (3, [1], attach (mkId 1)) >>= \j -> put j (4, [2], attach (mkId 2)))
        otherWay <-
            expectRight
                "the other way"
                (put start (4, [2], attach (mkId 2)) >>= \j -> put j (3, [1], attach (mkId 1)))
        labelsOf oneWay `shouldBe` [mkId 1, mkId 2]
        labelsOf otherWay `shouldBe` [mkId 1, mkId 2]

    it "FR-VER-001 refuses moving a name the writer had already seen attached" $ do
        attached <- expectRight "attaching" (put start (3, [1], attach (mkId 1)))
        put attached (4, [1, 2, 3], attach (mkId 2))
            `shouldBe` Left (NotAllowed [BookLabelError (LabelTaken name [mkId 1])])

    it "FR-VER-001 merges the same name attached in parallel to the same record" $ do
        attached <-
            expectRight "both" (put start (3, [1], attach (mkId 1)) >>= \j -> put j (4, [1], attach (mkId 1)))
        labelsOf attached `shouldBe` [mkId 1]
