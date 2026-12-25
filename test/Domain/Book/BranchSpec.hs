-- | 分岐が残っている間の、自端末の系列の決め方（設計書 9.5.2）。
module Domain.Book.BranchSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Test.Hspec

import Data.Set qualified as Set

import Domain.Book.Branch
import Domain.Book.Transaction
import Domain.Book.TxHistory (TxHistory)
import Domain.Shared.Actor (declaredUser)
import Support.Fixtures (mkId)


-- | 1 から分かれた、2 → 4 → 7 と 3 → 5 の二つの系列。
history :: TxHistory
history =
    [ (TxHeader (mkId 90) (mkId n) link (declaredUser "owner") (UTCTime (fromGregorian 2027 1 1) 0), [])
    | (n, link) <-
        [ (1, Genesis)
        , (2, Follows (mkId 1))
        , (3, Follows (mkId 1))
        , (4, Follows (mkId 2))
        , (5, Follows (mkId 3))
        , (7, Follows (mkId 4))
        ]
    ]


ownTip :: [Int] -> [Int]
ownTip own =
    [ n | n <- [1 .. 9], mkId n == ownBranchTip history (Set.fromList (map mkId own)) (mkId 5 :| [mkId 7])
    ]


spec :: Spec
spec = describe "9.5.2 FR-DST-009 自端末の系列" do
    it "follows the branch that holds this terminal's own records, whichever tip has the smaller id" do
        ownTip [1, 3] `shouldBe` [5]
        ownTip [1, 2] `shouldBe` [7]
        ownTip [1, 2, 4] `shouldBe` [7]
    it "settles on the smallest tip when neither branch has a record of this terminal" do
        ownTip [] `shouldBe` [5]
        ownTip [1] `shouldBe` [5]
