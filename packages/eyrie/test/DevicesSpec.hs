{- | 二台の端末で、書く・抹消する・まとめる・ファイルを渡す・電源を落とす、をランダムに混ぜる（NFR-EYR-011）。

渡し方は、ファイルをそのまま写すのと、取り込むのと、二通りある。どの並びでも、開いた値と、開き直した値は一致する。
-}
module DevicesSpec (spec) where

import Control.Monad (foldM)
import Data.Foldable (for_)
import Data.IORef
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Test.Hspec
import Test.QuickCheck

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Eyrie
import Eyrie.Digest
import Eyrie.Record (Done (..), heads)
import Eyrie.Store
import Eyrie.Testing.Bank
import Eyrie.Testing.Disk
import Eyrie.Testing.Passbook
import Passbooks
import Sharing


data Step
    = Say Int Said
    | Pack
    | -- | もう一台から、ファイルを写す
      Fetch
    | -- | もう一台から、足りないものを取り込む
      Receive
    | -- | 何番目の操作の後で、電源が落ちる
      Crash Int Said
    deriving stock Show


data Said
    = Earn Int
    | Spend Int
    | Label' Int
    | Jot Int
    | -- | 何番目のメモを消すか
      Forget Int
    | -- | もう一つの端末が書く
      ByDeputy Int
    | Dismiss
    deriving stock Show


steps :: Gen [(Bool, Step)]
steps = resize 35 (listOf1 ((,) <$> arbitrary <*> step'))
    where
        step' =
            frequency
                [ (8, Say <$> chooseInt (0, 3) <*> spoken')
                , (2, pure Pack)
                , (3, pure Fetch)
                , (3, pure Receive)
                , (2, Crash <$> chooseInt (0, 40) <*> spoken')
                ]
        spoken' =
            frequency
                [ (3, Earn <$> chooseInt (1, 50))
                , (2, Spend <$> chooseInt (1, 90))
                , (1, Label' <$> chooseInt (1, 3))
                , (4, Jot <$> chooseInt (0, 999))
                , (3, Forget <$> chooseInt (0, 5))
                , (7, ByDeputy <$> chooseInt (1, 50))
                , (4, pure Dismiss)
                ]


data World = World {
    here :: Disk
    , there :: Disk
    , jotted :: Map ValueRef Plain
    , ours :: Book
    -- ^ here の端末が使う方式
    , theirs :: Book
    }


spec :: Spec
spec = do
    describe "二台の端末" (mixing passbook passbook)
    describe "FR-EYR-108 ダイジェストの方式が違う、二台の端末" (mixing younger elder)


mixing :: Book -> Book -> Spec
mixing mine yours = do
    it "NFR-EYR-011 EI-1 EI-5 EI-7 どの並びでも、書いたものは残り、消したものは戻らず、最後は同じ答えになる" do
        checkCoverage $ forAllShrink steps (shrinkList (const [])) \chosen' -> ioProperty do
            (_, base) <- onDisk emptyDisk founded
            end <- foldM act (World base base Map.empty mine yours) (zip [0 ..] chosen')
            -- 互いに渡し合ってから、それぞれ開く
            let
                both = copied (there end) (here end)
                back = copied (here end) (there end)
            (one, oneDisk) <- onDisk both (openingAs mine)
            (two, twoDisk) <- onDisk back (openingAs yours)
            let
                known = Map.keysSet (judgements (calculated one))
                gone = erasures one
            answers one `shouldBe` answers two
            erasures two `shouldBe` gone
            for_ [(oneDisk, one), (twoDisk, two)] \(disk, r) -> do
                Map.size (Map.filter (`elem` withValues disk) (Map.restrictKeys (jotted end) gone)) `shouldBe` 0
                notArrived r `shouldBe` Set.empty
            read' <-
                fst <$> onDisk oneDisk \store -> do
                    r <- openingAs mine store
                    Map.traverseWithKey (\ref _ -> readValue r ref) (Map.withoutKeys (jotted end) gone)
            fmap Right (Present <$> Map.withoutKeys (jotted end) gone) `shouldBe` read'
            pure
                ( cover 40 (Set.size (heads one) > 1) "分岐がある"
                    . cover 1 (isConflicted one) "競合がある"
                    . cover 10 (not (Set.null gone)) "抹消がある"
                    . cover 6 (any isBeyond (judgements (calculated one))) "境界の外の記録がある"
                    . cover (if writesAlike then 0 else 50) (Set.size (Set.map digestName known) > 1) "方式が混ざっている"
                    . cover 20 (any (isPack . fst) (Map.toList (filesOf oneDisk))) "まとめたファイルがある"
                    $ Set.size known > 0
                )

    it "FR-EYR-045 FR-EYR-056 届く順・まとまり・重なりによらず、同じ答えになる" do
        checkCoverage $ forAllShrink steps (shrinkList (const [])) \chosen' -> ioProperty do
            (_, base) <- onDisk emptyDisk founded
            end <- foldM act (World base base Map.empty mine yours) (zip [0 ..] chosen')
            ((whole, envelopes), _) <- onDisk (copied (there end) (here end)) \store -> do
                r <- openingAs mine store
                (r,) <$> everythingFor r Set.empty
            repeated <- generate (sublistOf envelopes)
            mixed <- generate (shuffle (envelopes <> repeated))
            parts <- generate (inParts mixed)
            let
                came = 1 < length parts
            held' <- newIORef False
            _ <- onDisk base \store -> do
                r <- openingAs yours store
                done <- foldM (takingPart held') r parts
                answers done `shouldBe` answers whole
                erasures done `shouldBe` erasures whole
                troubles done `shouldBe` []
                waiting done `shouldBe` Map.empty
                agreed yours done store
            waited <- readIORef held'
            pure
                ( cover 40 waited "親を待ったものがある"
                    . cover 40 came "分けて届いた"
                    . cover 6 (any isBeyond (judgements (calculated whole))) "境界の外の記録がある"
                    . cover 10 (not (Set.null (erasures whole))) "抹消がある"
                    $ True
                )
    where
        writesAlike = forNew (digests mine) == forNew (digests yours)
        inParts = \case
            [] -> pure []
            es -> do
                n <- chooseInt (1, length es)
                (take n es :) <$> inParts (drop n es)
        takingPart held' r part = do
            got <- taking r part
            if Map.null (waiting (recordNow got)) then pure () else writeIORef held' True
            turnedAway got `shouldBe` []
            pure (recordNow got)
        isConflicted r = case reading (calculated r) of
            Conflicted _ -> True
            Agreed _ _ -> False
        isBeyond = \case
            BeyondBoundary _ -> True
            _ -> False
        isPack = (== Within Packs) . room


-- | 手元の値と、開き直した値が一致する。
agreed :: Book -> Passbook -> Store -> Expectation
agreed book r store = do
    reopened <- openingAs book store
    answers reopened `shouldBe` answers r
    erasures reopened `shouldBe` erasures r
    notArrived reopened `shouldBe` notArrived r


copied :: Disk -> Disk -> Disk
copied from to = Map.foldrWithKey putFile to (filesOf from `Map.difference` filesOf to)


act :: World -> (Int, (Bool, Step)) -> IO World
act w (at, (swapped, step')) = turned <$> go (turned w)
    where
        turned v = if swapped then World (there v) (here v) (jotted v) (theirs v) (ours v) else v
        go v = case step' of
            Fetch -> pure v {here = copied (there v) (here v)}
            Receive -> do
                (others, _) <- onDisk (there v) (openingAs (theirs v))
                (_, disk) <- onDisk (here v) \store -> do
                    r <- openingAs (ours v) store
                    sent <-
                        fst <$> onDisk (there v) (\other -> openingAs (theirs v) other >>= (`everythingFor` summary r))
                    got <- taking r sent
                    agreed (ours v) (recordNow got) store
                    -- 相手が持つものは、すべて持つ
                    Map.keysSet (judgements (calculated others))
                        `shouldSatisfy` (`Set.isSubsetOf` Map.keysSet (judgements (calculated (recordNow got))))
                    turnedAway got `shouldBe` []
                    waiting (recordNow got) `shouldBe` Map.empty
                settled v disk
            Pack -> do
                (_, disk) <- onDisk (here v) \store -> do
                    r <- openingAs (ours v) store
                    packed <- pack r >>= outcome
                    answers packed `shouldBe` answers r
                settled v disk
            Say n said' -> do
                (jots, disk) <- onDisk (here v) (saying at v n said')
                settled v {jotted = Map.union jots (jotted v)} disk
            Crash n said' -> do
                written <- newIORef Map.empty
                r <- withDisk (StopAfter n) (here v) \store -> saying at v 0 said' store >>= writeIORef written
                jots <- readIORef written
                lost <- generate (loseUnsynced (leaves r))
                settled v {jotted = Map.union jots (jotted v)} lost
        settled v disk = do
            (_, later) <- onDisk disk (openingAs (ours v))
            pure v {here = later}


-- | 断られることもある。書けたときは、返した値と開き直した値が一致する。
saying :: Int -> World -> Int -> Said -> Store -> IO (Map ValueRef Plain)
saying at w n said' store = do
    r <- openingAs (ours w) store
    let
        choices = Set.toList (heads r)
        parent = foldr const (rootOf r) (drop (n `mod` max 1 (length choices)) choices)
        remembered = Map.keys (jotted w)
        one = case said' of
            Earn amount -> banking (Deposit 0 0 amount)
            Spend amount -> banking (Withdrawal 0 0 amount)
            Label' name -> banking (Rename 0 name)
            Jot k -> noting (T.pack ("jot-" <> show at <> "-" <> show k))
            Forget k ->
                maybe
                    (banking (Deposit 0 0 1))
                    erasing
                    (foldr (const . Just) Nothing (drop (k `mod` max 1 (length remembered)) remembered))
            ByDeputy amount -> banking (Deposit 0 0 amount)
            Dismiss -> banking (Deposit 0 0 1)
    result' <- case said' of
        ByDeputy _ -> saysAs "deputy" (theDeputy r) r parent (one :| [])
        Dismiss -> saysAs "founder" (theFounder r) r parent (dismissing r)
        _ -> saysAs "founder" (theFounder r) r parent (one :| [])
    case result' of
        Left _ -> pure Map.empty
        Right done -> do
            let
                r' = result done
                new = Set.toList (Set.difference (heads r') (heads r))
            agreed (ours w) r' store
            pure (Map.fromList [(ValueRef h 0, text) | h <- new, Typed "note" _ (Redactable text) <- [one]])
