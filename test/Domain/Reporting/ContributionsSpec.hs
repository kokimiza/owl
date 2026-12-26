-- | 表示行の寄与明細（設計書 6.12・12.4）：詰めて持っても、列で持つのと同じ値であること。
module Domain.Reporting.ContributionsSpec (spec) where

import Data.Data (Data, cast, constrFields, gmapQ, showConstr, toConstr)
import Data.Int (Int64)
import Data.Maybe (catMaybes)
import Test.Hspec
import Test.QuickCheck

import Data.UUID.Types qualified as UUID

import Domain.Reporting.Contributions
import Domain.Shared.Id (Id (..), LineId (..))
import Domain.Shared.Money (Currency (JPY), Money (..))
import Support.Heap (closuresWithin)


spec :: Spec
spec = describe "Domain.Reporting.Contributions" $ do
    describe "FR-TRC-021 6.12 寄与明細" $ do
        it "gives back every line and amount in the same order, whatever the size of the amounts" $
            checkCoverage $
                forAll someLines \lines' ->
                    cover 20 (any (tooLarge . amountOf) lines') "Int64 に収まらない金額がある"
                        $ cover 20 (not (null lines') && not (any (tooLarge . amountOf) lines')) "すべて収まる"
                        $ contributionList (packContributions lines') === lines'
        it "keeps the amounts at the edges of what a machine word holds" $ do
            let
                edges =
                    [ (LineId entry number, Money JPY amount)
                    | number <- [0, 1, maxBound, minBound]
                    , amount <- [0, 1, -1, smallest, largest, smallest - 1, largest + 1, 10 ^ (40 :: Int)]
                    ]
                entry = Id (UUID.fromWords64 maxBound 1)
            contributionList (packContributions edges) `shouldBe` edges
            [contributionList (packContributions [edge]) | edge <- edges] `shouldBe` map pure edges
        it "is equal exactly when the lines are" $
            forAll ((,) <$> someLines <*> someLines) \(a, b) ->
                forAll (elements [a, b, reverse a, drop 1 a]) \c ->
                    (packContributions a == packContributions c) === (a == c)
        it "shows itself to a generic walk as the list of the lines" $
            forAll someLines \lines' -> do
                let
                    packed = packContributions lines'
                    children :: Data d => d -> [[(LineId, Money)]]
                    children = catMaybes . gmapQ cast
                children packed `shouldBe` [lines']
                (showConstr (toConstr packed), constrFields (toConstr packed)) `shouldBe` ("fromList", [])
    describe "12.4 NFR-PRF-006 持ち方" $
        it "holds many lines without an object for each of them" $ do
            let
                sizeOf n = do
                    let
                        packed =
                            packContributions
                                [(LineId (Id (UUID.fromWords64 0 k)) 1, Money JPY (fromIntegral k)) | k <- [1 .. n]]
                    -- 中身を計算し終えてから数える（先送りの計算を 1 件と数えない）
                    length (show packed) `shouldSatisfy` (> 0)
                    closuresWithin 1000 packed
            few <- sizeOf 2
            many <- sizeOf 500
            few `shouldSatisfy` (> 0)
            many `shouldBe` few
    where
        amountOf (_, Money _ amount) = amount
        tooLarge amount = amount < smallest || amount > largest
        smallest = toInteger (minBound @Int64)
        largest = toInteger (maxBound @Int64)
        someLines = do
            wide <- arbitrary
            listOf ((,) <$> (LineId . Id <$> someId <*> arbitrary) <*> (Money JPY <$> someAmount wide))
        someId = UUID.fromWords64 <$> arbitrary <*> arbitrary
        someAmount wide = frequency ((5, arbitrary) : [(1, (* 10 ^ (30 :: Int)) <$> arbitrary) | wide])
