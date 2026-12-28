-- | 連名の試験の道具（FR-EYR-142、143）。
module Cosigning (a, u, using, judged, refusedFor, sealed) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Set (Set)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie
import Eyrie.Testing.Bank hiding (Close)
import Eyrie.Testing.Disk
import Eyrie.Testing.Passbook
import Eyrie.Testing.Scenario
import Passbooks
import Support


-- | 端末 @a@ が、利用者の鍵 @u@ の権限を使ったと書く。
a, u :: Principal
a = founder origin
u = approver origin


using :: Set Principal -> [Permission] -> Int -> CommitId -> [Control Permission] -> Recorded
using with asked i parent cs =
    Recorded
        ( Footprint
            (sampleId i)
            ( Events
                parent
                (Signed a with (Map.fromList [(a, Set.fromList [Write, Manage]), (u, Set.fromList asked)]))
                (Map.fromList (zip [0 ..] cs))
            )
        )
        [Administer]


judged :: [Recorded] -> IO (Map CommitId (Judgement Permission Problem), Authority Permission)
judged ws = do
    e <- evaluation <$> receive ws (founding origin)
    -- 除外されたコミットの支配イベントが効いていないことも見るので、すべてのコミットの後を合わせる
    pure (judgements e, foldMap (foldMap id . authorityOf e) (Map.keys (judgements e)))


refusedFor :: [Refusal Permission] -> Judgement Permission Problem -> Bool
refusedFor reasons = \case
    Unauthorised found -> foldMap pure found == reasons
    _ -> False


-- | 承認だけができる鍵と、鍵を持たない許しを登録した記録。
sealed :: IO (Disk, Passbook, Principal)
sealed = do
    (r, disk) <- onDisk emptyDisk \store -> do
        r <- founded store
        says
            r
            ( governing (Enrol (Enrolment (Set.singleton Approve) Nothing ItsSignature)) "seal"
                :| [governing (Enrol (Enrolment (Set.singleton Approve) Nothing NoProof)) ""]
            )
            >>= outcome
    h <- sole r
    pure (disk, r, Principal h 0)
