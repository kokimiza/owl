-- | 届いたコミットを、いまの記録に照らして確かめる（設計書 5.3）。ファイルは、前からある本文を読み直すだけで、変えない。
module Eyrie.Weigh
    ( Weighed (..)
    , Verdict (..)
    , TurnedAway (..)
    , weigh
    )
where

import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT)
import Data.Map.Strict (Map)
import Data.Maybe (isJust)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Appraise
import Eyrie.Commit
import Eyrie.Failure
import Eyrie.Format.Commit
import Eyrie.History (Defect (..), fitting)
import Eyrie.Record
import Eyrie.Shelf
import Eyrie.Sketch
import Eyrie.Vouch

import Eyrie.Judge qualified as Judge


-- | 'after' は加えた後の記録で、新しいコミットの置き場所は、まだ決まっていない。
data Weighed permission event state violation = Weighed {
    after :: Record permission event state violation
    , passed :: [CommitId]
    -- ^ 履歴に入れるもの。親が先
    , shifts :: Map CommitId (Judge.Change permission violation)
    , rejects :: Map CommitId Verdict
    }


-- | 履歴に入れない。
data Verdict
    = Later Need
    | Never TurnedAway


-- | 何度受け取っても変わらない理由。
data TurnedAway
    = Spoiled Unreadable
    | Untrue CommitId Rejection
    | Unfit CommitId Defect
    deriving stock (Eq, Show)


-- | 渡すのは、まだ持っていないものだけ。
weigh
    :: (Eq violation, Ord permission)
    => Record permission event state violation
    -> Map CommitId (Commit Unverified)
    -> ExceptT Misread IO (Weighed permission event state violation)
weigh r new = do
    shelf <- lift (newShelf (custody r) (store r) (label r))
    weighed
        <$> reappraise
            app
            (entriesFrom app shelf (Map.keysSet (files r)) known (entriesOf app new))
            known
            (calculated r)
            (undecided <> entering)
    where
        app = application r
        settled = everyKept r
        undecided = map fst (unread r)
        checked =
            vouch
                app
                (secret r)
                ( Trusted
                    (`Map.member` settled)
                    (\i -> any (isJust . strange) (Map.lookup i settled))
                    (enrolled r)
                )
                (sketch app Map.empty <$> new)
        arriving = reverse (footprints checked)
        (_, defects) = fitting (undecided <> arriving) (Judge.history (calculated r))
        entering = filter ((`Map.notMember` defects) . identity) arriving
        known = Map.union settled (Map.withoutKeys (vouched checked) (Map.keysSet defects))

        weighed appraised =
            Weighed
                r {
                    calculated = judged
                    , kept = kept'
                    , unread = [(f, k) | f <- leftOut appraised, Just k <- [Map.lookup (identity f) known]]
                    , enrolled = Map.filterWithKey (\p _ -> Map.member (enrolledIn p) known) (registered checked)
                    , erasures = declared judged kept'
                    }
                (map identity entering)
                (Judge.changes (progress appraised))
                (Map.union (Map.mapWithKey misfit defects) (foldMap refusal (refused checked)))
            where
                judged = Judge.evaluation (progress appraised)
                kept' = Map.withoutKeys known (Set.fromList (identity <$> leftOut appraised))


misfit :: CommitId -> Defect -> Verdict
misfit i = \case
    MissingParents parents -> Later (Parents (foldMap Set.singleton parents))
    defect -> Never (Unfit i defect)


refusal :: Trouble -> Map CommitId Verdict
refusal = \case
    Rejected i (CannotCheck _) -> Map.singleton i (Later Upgrade)
    Rejected i reason -> Map.singleton i (Never (Untrue i reason))
    NotUnderstood i _ -> Map.singleton i (Later Upgrade)
    Orphaned i missing -> Map.singleton i (Later (Parents missing))
    Misplaced i defect -> Map.singleton i (misfit i defect)
    -- 封筒の失敗は、ここまで来ない
    Unreadable _ _ -> Map.empty
    NoKey _ _ -> Map.empty
