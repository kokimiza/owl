-- | 試験で使う、履歴の組み立てと計算。
module Support
    ( Evaluated
    , origin
    , signedAs
    , entry
    , deposit
    , control
    , mergeOf
    , resolutionOf
    , begun
    , receive
    , reads'
    , bodiesOf
    , receiveChoosing
    , recovery
    , controls
    , refusedByRule
    , refusedByRule'
    , settled
    , settledChoosing
    , continued
    , oneByOne
    )
where

import Control.Monad (foldM)
import Data.Functor.Identity (runIdentity)
import Data.Map.Strict (Map)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie
import Eyrie.Testing.Bank
import Eyrie.Testing.Scenario


type Evaluated = Evaluation Permission Balances Problem


origin :: CommitId
origin = sampleId 0


signedAs :: Principal -> [(Principal, [Permission])] -> Signed Permission
signedAs who = Signed who Set.empty . Map.fromList . map (fmap Set.fromList)


entry :: Int -> CommitId -> Principal -> [Event] -> Recorded
entry i parent who = Recorded (Footprint (sampleId i) (Events parent (signedAs who [(who, [Write])]) Map.empty))


control :: Int -> CommitId -> Principal -> Control Permission -> Recorded
control i parent who c = controls i parent who [c]


-- | 権限は足りるが、規則が断るコミット。支配イベントを紛れ込ませている。
refusedByRule :: CommitId -> [(Int, Control Permission)] -> Recorded
refusedByRule i = refusedByRule' i origin


refusedByRule' :: CommitId -> CommitId -> [(Int, Control Permission)] -> Recorded
refusedByRule' i parent cs =
    Recorded
        ( Footprint
            i
            (Events parent (signedAs who [(who, [Write, Manage])]) (Map.fromList cs))
        )
        [Deposit 1 1 (-1)]
    where
        who = Principal origin 0


-- | 支配イベントだけのコミット。
controls :: Int -> CommitId -> Principal -> [Control Permission] -> Recorded
controls i parent who cs =
    Recorded
        ( Footprint
            (sampleId i)
            (Events parent (signedAs who [(who, [Manage])]) (Map.fromList (zip [0 ..] cs)))
        )
        [Administer | _ <- cs]


-- | 一度だけ使える主体での復旧：後継（イベント 0）と新しい端末（イベント 1）を登録し、鍵を二つに渡して、残りを行う。
recovery :: Int -> CommitId -> Principal -> KeyName -> [Control Permission] -> Recorded
recovery i parent who key more =
    controls i parent who $
        [ EnrolForOneUse rights
        , Enrol (Enrolment rights Nothing ItsSignature)
        , Entrust key (Set.fromList [EnrolledHere 0, EnrolledHere 1])
        ]
            <> more
    where
        rights = Set.fromList [Write, Manage]


mergeOf :: Int -> [Int] -> Recorded
mergeOf i ps = Recorded (Footprint (sampleId i) (Merge (Set.fromList (map sampleId ps)))) []


resolutionOf :: Int -> [Int] -> [Int] -> Principal -> Recorded
resolutionOf i ps drops who =
    Recorded
        ( Footprint
            (sampleId i)
            ( Resolution
                (Set.fromList (map sampleId ps))
                (Set.fromList (map sampleId drops))
                (signedAs who [(who, [Write])])
            )
        )
        []


deposit :: CommitId -> CommitId -> Recorded
deposit i parent = Recorded (Footprint i (Events parent (signedAs who [(who, [Write])]) Map.empty)) [Deposit 1 0 10]
    where
        who = founder origin


type Bodies = Map CommitId [Event]


bodiesOf :: [Recorded] -> Bodies
bodiesOf ws = Map.fromList [(identity (footprint w), events w) | w <- ws]


reads' :: Applicative m => Bodies -> CommitId -> m [Event]
reads' bodies i = pure (Map.findWithDefault [] i bodies)


begun :: Recorded -> Maybe Defect
begun w = either Just (const Nothing) (runIdentity (evaluate bank (reads' (bodiesOf [w])) (footprint w)))


receive :: [Recorded] -> Recorded -> IO (Progress Permission Balances Problem)
receive = receiveChoosing Map.empty


-- | 一度だけ使える主体の使用を、人が選んだ後の計算。
receiveChoosing
    :: Map Principal CommitId -> [Recorded] -> Recorded -> IO (Progress Permission Balances Problem)
receiveChoosing choice ws first =
    evaluate rules fetch (footprint first)
        >>= either (fail . show) (advance rules fetch (map footprint ws))
    where
        rules = bank {chosen = choice}
        fetch = reads' (bodiesOf (first : ws))


-- | 履歴を一度に渡した結果。
settled :: Scenario -> Evaluated
settled = settledChoosing Map.empty


settledChoosing :: Map Principal CommitId -> Scenario -> Evaluated
settledChoosing choice s = case runIdentity (evaluate rules fetch (footprint (root s))) of
    Left defect -> error ("the root was refused: " <> show defect)
    Right e -> evaluation (runIdentity (advance rules fetch (map footprint (later s)) e))
    where
        rules = bank {chosen = choice}
        fetch = reads' (bodiesOf (root s : later s))


-- | 続きを加えた結果。すでにあるコミットの本文も読めるよう、全体を渡す。
continued :: Scenario -> [Recorded] -> Evaluated -> Progress Permission Balances Problem
continued s ws = runIdentity . advance bank (reads' (bodiesOf (root s : later s))) (map footprint ws)


-- | 一つずつ届いたときの計算。
oneByOne :: [Recorded] -> Recorded -> IO Evaluated
oneByOne ws first = do
    begin' <- either (fail . show) pure =<< evaluate bank fetch (footprint first)
    foldM (\e w -> evaluation <$> advance bank fetch [footprint w] e) begin' ws
    where
        fetch = reads' (bodiesOf (first : ws))
