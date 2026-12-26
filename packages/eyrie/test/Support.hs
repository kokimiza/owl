-- | 試験で使う、履歴の組み立てと計算。
module Support
    ( Judged
    , origin
    , signedAs
    , entry
    , deposit
    , control
    , mergeOf
    , resolutionOf
    , begun
    , receive
    , settled
    , continued
    )
where

import Data.Functor.Identity (runIdentity)
import Data.Map.Strict (Map)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie
import Eyrie.Testing.Bank
import Eyrie.Testing.Scenario


type Judged = Evaluation Permission Balances Problem


origin :: CommitId
origin = sampleId 0


signedAs :: Principal -> [(Principal, [Permission])] -> Signed Permission
signedAs who = Signed who . Map.fromList . map (fmap Set.fromList)


entry :: Int -> CommitId -> Principal -> [Event] -> Written
entry i parent who = Written (Footprint (sampleId i) (Events parent (signedAs who [(who, [Write])]) Map.empty))


control :: Int -> CommitId -> Principal -> Control Permission -> Written
control i parent who c =
    Written
        (Footprint (sampleId i) (Events parent (signedAs who [(who, [Manage])]) (Map.singleton 0 c)))
        [Administer]


mergeOf :: Int -> [Int] -> Written
mergeOf i ps = Written (Footprint (sampleId i) (Merge (Set.fromList (map sampleId ps)))) []


resolutionOf :: Int -> [Int] -> [Int] -> Principal -> Written
resolutionOf i ps drops who =
    Written
        ( Footprint
            (sampleId i)
            ( Resolution
                (Set.fromList (map sampleId ps))
                (Set.fromList (map sampleId drops))
                (signedAs who [(who, [Write])])
            )
        )
        []


deposit :: CommitId -> CommitId -> Written
deposit i parent = Written (Footprint i (Events parent (signedAs who [(who, [Write])]) Map.empty)) [Deposit 1 0 10]
    where
        who = founder origin


type Bodies = Map CommitId [Event]


bodiesOf :: [Written] -> Bodies
bodiesOf ws = Map.fromList [(identity (footprint w), events w) | w <- ws]


reads' :: Applicative m => Bodies -> CommitId -> m [Event]
reads' bodies i = pure (Map.findWithDefault [] i bodies)


begun :: Written -> Maybe Defect
begun w = either Just (const Nothing) (runIdentity (evaluate bank (reads' (bodiesOf [w])) (footprint w)))


receive :: [Written] -> Written -> IO (Progress Permission Balances Problem)
receive ws first =
    evaluate bank fetch (footprint first)
        >>= either (fail . show) (advance bank fetch (map footprint ws))
    where
        fetch = reads' (bodiesOf (first : ws))


-- | 履歴を一度に渡した結果。
settled :: Scenario -> Judged
settled s = case runIdentity (evaluate bank fetch (footprint (root s))) of
    Left defect -> error ("the root was refused: " <> show defect)
    Right e -> evaluation (runIdentity (advance bank fetch (map footprint (later s)) e))
    where
        fetch = reads' (bodiesOf (root s : later s))


-- | 続きを加えた結果。すでにあるコミットの本文も読めるよう、全体を渡す。
continued :: Scenario -> [Written] -> Judged -> Progress Permission Balances Problem
continued s ws = runIdentity . advance bank (reads' (bodiesOf (root s : later s))) (map footprint ws)
