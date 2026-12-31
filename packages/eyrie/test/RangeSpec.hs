-- | 本文を読み直す（設計書 6.5）。
module RangeSpec (spec) where

import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie
import Eyrie.Record (CommitRef (..))
import Eyrie.Testing.Bank
import Eyrie.Testing.Disk
import Eyrie.Testing.Passbook
import Passbooks


spec :: Spec
spec = describe "本文を読み直す" do
    it "NFR-EYR-001 親が必ず先に来る順で、すべてを一度ずつ渡す" do
        r <- forked
        seen <- telling r (wholeRange r)
        Set.fromList (map (identity . judgedFootprint) seen)
            `shouldBe` Map.keysSet (judgements (calculated r))
        length seen `shouldBe` Map.size (judgements (calculated r))
        let
            ids = map (identity . judgedFootprint) seen
            before' = Map.fromList (zip ids (scanl (flip Set.insert) Set.empty ids))
        [ i
          | j <- seen
          , let
                i = identity (judgedFootprint j)
          , not
                ( Set.fromList (parentsOf (lineage (judgedFootprint j)))
                    `Set.isSubsetOf` Map.findWithDefault Set.empty i before'
                )
          ]
            `shouldBe` []
        [ i
          | j <- seen
          , let
                i = identity (judgedFootprint j)
          , judgementOf (calculated r) i /= Just (judgedAs j)
          ]
            `shouldBe` []

    it "統合には中身がなく、ほかにはある" do
        r <- forked
        seen <- telling r (wholeRange r)
        let
            isMerge j = case lineage (judgedFootprint j) of
                Merge _ -> True
                _ -> False
        length (filter isMerge seen) `shouldBe` 1
        [isMerge j | j <- seen, judgedEntry j == Nothing] `shouldBe` [True]
        deposited seen `shouldBe` Set.fromList [100, 1, 2, 3]

    it "範囲で、祖先を除ける。足跡で、読むものを絞れる" do
        r <- forked
        whole <- telling r (wholeRange r)
        let
            merges = Set.fromList [CommitRef (identity f) | f <- map judgedFootprint whole, Merge _ <- [lineage f]]
        length merges `shouldBe` 1
        later <- telling r (excluding merges (wholeRange r))
        deposited later `shouldBe` Set.fromList [3]
        earlier <- telling r (rangeFrom merges)
        deposited earlier `shouldBe` Set.fromList [100, 1, 2]
        byDeputy <-
            telling r (matching (\f -> fmap author (signedBy (lineage f)) == Just (theDeputy r)) (wholeRange r))
        deposited byDeputy `shouldBe` Set.fromList [2]

        none <- telling r (matching (const True) (matching (const False) (wholeRange r)))
        length none `shouldBe` 0
        remaining <- telling r (excluding Set.empty (excluding merges (wholeRange r)))
        deposited remaining `shouldBe` Set.fromList [3]

    it "その先端から知っているコミットだけを、祖先とみなす" do
        r <- forked
        whole <- telling r (wholeRange r)
        let
            everything = map (identity . judgedFootprint) whole
        for_ everything \top -> do
            below <- telling r (rangeFrom (Set.singleton (CommitRef top)))
            filter (precedes r (CommitRef top)) everything `shouldBe` map (identity . judgedFootprint) below
        other <- fst <$> onDisk emptyDisk founded
        filter (precedes r (CommitRef (rootOf r))) [rootOf other] `shouldBe` []

    it "この記録にないコミットまでは、読めない" do
        r <- forked
        other <- fst <$> onDisk emptyDisk founded
        result' <-
            foldCommits
                r
                (rangeFrom (Set.singleton (CommitRef (rootOf other))))
                (\n _ -> n + 1)
                (0 :: Int)
        result' `shouldBe` Left (Gone (rootOf other))


telling :: Passbook -> Range () Permission -> IO [Judged Permission Act Problem]
telling r range = foldCommits r range (flip (:)) [] >>= either (fail . show) (pure . reverse)


deposited :: [Judged Permission Act Problem] -> Set.Set Int
deposited seen =
    Set.fromList [n | j <- seen, Just e <- [judgedEntry j], Banking (Deposit _ _ n) <- spoken e]


-- | 1 と 2 が並行し、合わせた後に 3 を書いた記録。
forked :: IO Passbook
forked = do
    (_, base) <- onDisk emptyDisk founded
    (_, one) <- onDisk base \store -> opening store >>= \r -> says r (depositing 1) >>= outcome
    (_, two) <- onDisk base \store -> do
        r <- opening store
        h <- sole r
        saysAs "deputy" (theDeputy r) r h (depositing 2) >>= outcome
    fst <$> onDisk (Map.foldrWithKey putFile one (filesOf two)) \store -> do
        both <- opening store
        joined <- mergeHeads both (theFounder both) >>= outcome
        says joined (depositing 3) >>= outcome
    where
        depositing n = banking (Deposit 0 0 n) :| []
