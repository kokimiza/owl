{- | 二台の端末で、書く・抹消する・まとめる・ファイルを渡す・電源を落とす、をランダムに混ぜる（NFR-EYR-011）。

渡すのはファイルそのもので、取り込みの検査は通らない。どの並びでも、開いた値と、開き直した値は一致する。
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
import Eyrie.Testing.Bank
import Eyrie.Testing.Disk
import Eyrie.Testing.Passbook
import Passbooks


data Step
    = Say Int Said
    | Pack
    | -- | もう一台から、ファイルを写す
      Fetch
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
    deriving stock Show


steps :: Gen [(Bool, Step)]
steps = resize 25 (listOf1 ((,) <$> arbitrary <*> step'))
    where
        step' =
            frequency
                [ (8, Say <$> chooseInt (0, 3) <*> spoken')
                , (2, pure Pack)
                , (4, pure Fetch)
                , (2, Crash <$> chooseInt (0, 40) <*> spoken')
                ]
        spoken' =
            frequency
                [ (3, Earn <$> chooseInt (1, 50))
                , (2, Spend <$> chooseInt (1, 90))
                , (1, Label' <$> chooseInt (1, 3))
                , (4, Jot <$> chooseInt (0, 999))
                , (3, Forget <$> chooseInt (0, 5))
                ]


data World = World {
    here :: Disk
    , there :: Disk
    , jotted :: Map ValueRef Plain
    }


spec :: Spec
spec = describe "二台の端末" do
    it "NFR-EYR-011 EI-1 EI-5 EI-7 どの並びでも、書いたものは残り、消したものは戻らず、最後は同じ答えになる" do
        checkCoverage $ forAllShrink steps (shrinkList (const [])) \chosen' -> ioProperty do
            (_, base) <- onDisk emptyDisk founded
            end <- foldM act (World base base Map.empty) (zip [0 ..] chosen')
            -- 互いに渡し合ってから、それぞれ開く
            let
                both = copied (there end) (here end)
                back = copied (here end) (there end)
            (one, oneDisk) <- onDisk both opening
            (two, twoDisk) <- onDisk back opening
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
                    r <- opening store
                    Map.traverseWithKey (\ref _ -> readValue r ref) (Map.withoutKeys (jotted end) gone)
            fmap Right (Present <$> Map.withoutKeys (jotted end) gone) `shouldBe` read'
            pure
                ( cover 40 (Set.size (position one) > 1) "分岐がある"
                    . cover 5 (isConflicted one) "競合がある"
                    . cover 20 (not (Set.null gone)) "抹消がある"
                    . cover 20 (any (isPack . fst) (Map.toList (filesOf oneDisk))) "まとめたファイルがある"
                    $ Set.size known > 0
                )
    where
        isConflicted r = case reading (calculated r) of
            Conflicted _ -> True
            Agreed _ _ -> False
        isPack = T.isInfixOf "packs/" . T.pack


copied :: Disk -> Disk -> Disk
copied from to = Map.foldrWithKey putFile to (filesOf from `Map.difference` filesOf to)


act :: World -> (Int, (Bool, Step)) -> IO World
act w (at, (swapped, step')) = turned <$> go (turned w)
    where
        turned v = if swapped then World (there v) (here v) (jotted v) else v
        go v = case step' of
            Fetch -> pure v {here = copied (there v) (here v)}
            Pack -> do
                (_, disk) <- onDisk (here v) \store -> do
                    r <- opening store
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
            (_, later) <- onDisk disk opening
            pure v {here = later}


-- | 断られることもある。書けたときは、返した値と開き直した値が一致する。
saying :: Int -> World -> Int -> Said -> Store -> IO (Map ValueRef Plain)
saying at w n said' store = do
    r <- opening store
    let
        choices = Set.toList (position r)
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
    result' <- saysAs "founder" (theFounder r) r parent (one :| [])
    case result' of
        Left _ -> pure Map.empty
        Right done -> do
            let
                r' = result done
                new = Set.toList (Set.difference (position r') (position r))
            reopened <- opening store
            answers reopened `shouldBe` answers r'
            erasures reopened `shouldBe` erasures r'
            pure (Map.fromList [(ValueRef h 0, text) | h <- new, Typed "note" _ (Redactable text) <- [one]])
