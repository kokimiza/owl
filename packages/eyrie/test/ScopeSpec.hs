{-# OPTIONS_GHC -Wno-deferred-type-errors -fdefer-type-errors #-}

{- | 別の記録の参照と、開いた範囲の外での使い方を、型が断る（FR-EYR-094）。

断られる式は、このモジュールだけ型エラーを実行のときまで遅らせて書く。評価すると、型エラーの例外になる。公開しているものだけを使う。
-}
module ScopeSpec (spec) where

import Control.Exception (TypeError (..), evaluate, try)
import Data.Coerce (coerce)
import Data.Foldable (for_)
import Data.List (isInfixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie hiding (evaluate)
import Eyrie.Testing.Bank
import Eyrie.Testing.Disk
import Eyrie.Testing.Passbook
import Eyrie.Testing.Scenario (sampleId)
import Passbooks (bookName, custodian, foundingFor, onDisk)

import Eyrie.Access qualified as Access


spec :: Spec
spec = describe "FR-EYR-094 記録の取り違えを、型で防ぐ" do
    it "作る・開く・足す・読む・畳む・受け取るが、公開しているものだけでできる" do
        (sent, base) <- onDisk emptyDisk \store -> creating store \done -> completed done \ws r -> do
            ws `shouldBe` []
            problems r `shouldBe` []
            case current r of
                Agreed _ _ -> pure ()
                Conflicted _ -> expectationFailure "根だけで競合した"
            for_ (position r) \ref -> do
                fmap (holds (theirs r) Manage) (Access.authorityAt r ref) `shouldBe` Just True
                Access.keyNameAt r ref `shouldReturn` Right (sampleRecordKey 1 >>= nameOfKey bookName)
            wrote <- traverse (\h -> append r h (theirs r) (signerFor "founder") five) (Set.toList (position r))
            case wrote of
                [Right success] -> completed success \_ r' -> do
                    entries <- traverse (readEntry r') (Set.toList (position r'))
                    map (fmap (fmap (length . spoken))) entries `shouldBe` [Right (Just 1)]
                    -- 前の値から得た参照は、足した後の値でも使える
                    old <- traverse (readEntry r') (Set.toList (position r))
                    length old `shouldBe` 1
                    foldCommits r' (wholeRange r') (\n _ -> n + 1) (0 :: Int) >>= (`shouldBe` Right 2)
                    batch <- envelopesFor r' maxBound (lackedBy r' Set.empty)
                    either (fail . show) (\b -> pure (rootOf r', carried b)) batch
                _ -> fail "書けない"
        count <-
            fst <$> onDisk base \store -> opened' store \done -> completed done \_ r -> do
                fmap refersTo (locate r (fst sent)) `shouldBe` Just (fst sent)
                pure (Map.size (judgements (calculated r)))
        count `shouldBe` 2
        (adopted, _) <- onDisk emptyDisk \store ->
            withAdoptedRecord passbook custodian store bookName (fst sent) (snd sent) \done -> completed done \_ got ->
                pure (Map.size (judgements (calculated (recordNow got))))
        either (const 0) id adopted `shouldBe` 2

    it "この記録にない識別子からは、参照を作れない" do
        (_, base) <- onDisk emptyDisk \store -> creating store (const (pure ()))
        (foreign', _) <- onDisk emptyDisk \store -> creating store \done -> completed done \_ r -> pure (rootOf r)
        _ <- onDisk base \store -> opened' store \done -> completed done \_ r ->
            fmap refersTo (locate r foreign') `shouldBe` Nothing
        pure ()

    it "選択は提示された候補だけを受け付ける" do
        (_, base) <- onDisk emptyDisk \store -> creating store (const (pure ()))
        _ <- onDisk base \store -> do
            let
                binding = bindRecord passbook custodian store
                choose candidates = do
                    candidates `shouldBe` Map.empty
                    pure
                        ( Right (Map.singleton (Principal (sampleId 1) 0) (sampleId 2))
                            :: Either String (Map.Map Principal CommitId)
                        )
            withRecordChoosing Whole binding choose (const (pure ())) >>= \case
                Left (OutsideCandidates _ outside) -> Map.size outside `shouldBe` 1
                _ -> expectationFailure "候補外の選択を受け付けた"
        pure ()

    it "別の記録の参照は、根拠にも、読む相手にも、範囲にもできない" do
        illTyped \store -> opened' store \done -> completed done \_ one -> opened' store \other -> completed other \_ two ->
            traverse
                (\h -> () <$ append two h (theirs two) (signerFor "founder") five)
                (Set.toList (position one))
                >>= pure . length
        illTyped \store -> opened' store \done -> completed done \_ one -> opened' store \other -> completed other \_ two ->
            length <$> traverse (readEntry two) (Set.toList (position one))
        illTyped \store -> opened' store \done -> completed done \_ one -> opened' store \other -> completed other \_ two ->
            either (const 0) id <$> foldCommits two (wholeRange one) (\n _ -> n + 1) 0

    it "識別子を、確かめずに参照として使えない" do
        illTyped \store -> opened' store \done -> completed done \_ r -> either (const 0) length <$> readEntry r (rootOf r)

    it "記録も参照も、開いた範囲の外へ持ち出せない" do
        illTyped \store -> length <$> opened' store (\done -> completed done \_ r -> pure (position r))
        illTyped \store -> opened' store (\done -> completed done \_ r -> pure r) >>= \r -> pure (Set.size (position r))

    it "目印は、coerce でも付け替えられない" do
        illTyped \store -> opened' store \done -> completed done \_ one -> opened' store \other -> completed other \_ two ->
            length <$> traverse (readEntry two . coerce) (Set.toList (position one))
        illTyped \store -> opened' store \done -> completed done \_ one -> opened' store \other -> completed other \_ two ->
            pure (Set.size (Set.union (position (coerce one `asTypeOf` two)) (position two)))


-- | 型エラーで止まること。式の中の、ほかの失敗と取り違えないように、型エラーの例外だけを数える。
illTyped :: (Store -> IO Int) -> Expectation
illTyped act = do
    (_, base) <- onDisk emptyDisk \store -> creating store (const (pure ()))
    (got, _) <- onDisk base \store -> try (act store >>= evaluate)
    case got of
        Left (TypeError why) -> why `shouldSatisfy` isInfixOf "ScopeSpec.hs"
        Right n -> expectationFailure ("型が通った：" <> show n)


creating :: Store -> (forall s. Done (Record s Permission Act Balances Problem) -> IO a) -> IO a
creating store act =
    withNewRecord
        (bindRecord passbook custodian store)
        bookName
        (Founder 0 (signerFor "founder"))
        (foundingFor bookName)
        act
        >>= either (fail . show) pure


opened' :: Store -> (forall s. Done (Record s Permission Act Balances Problem) -> IO a) -> IO a
opened' store act = withRecord Compared (bindRecord passbook custodian store) act >>= either (fail . show) pure


theirs :: Record s Permission Act Balances Problem -> Principal
theirs r = Principal (rootOf r) 0


five :: Draft
five = draftOf (banking (Deposit 0 0 5) :| [])
