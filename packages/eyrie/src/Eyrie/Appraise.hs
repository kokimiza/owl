{- | 確かめ終えたコミットの採否を決める。知らない型を含むコミットは、除外されたときだけ採否の計算に残す（設計書 5.4）。

失効した端末が、知らない型のコミットを送って全員の追記を止めることを防ぐ。境界の外なら、中身が何でも答えに関わらない。
-}
module Eyrie.Appraise
    ( Appraised (..)
    , appraise
    , reappraise
    )
where

import Data.Map.Strict (Map)
import Data.Set (Set)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Application
import Eyrie.Commit
import Eyrie.History (Defect, footprintsIn, numberOf)
import Eyrie.Judge.Judgement
import Eyrie.Record

import Eyrie.Judge qualified as Judge


data Appraised permission state violation = Appraised {
    progress :: Judge.Progress permission state violation
    , leftOut :: [Footprint permission]
    -- ^ 知らない型を含むので、採否を決められないものと、その子孫。親が先
    }


-- | 根から計算する。渡すものは、親が先。
appraise
    :: (Eq violation, Ord permission)
    => Application permission event state violation
    -> Map CommitId (Kept event)
    -> Footprint permission
    -> [Footprint permission]
    -> Maybe (Either Defect (Appraised permission state violation))
appraise app known root rest =
    Judge.evaluate (ruling app) (lookupEntry known) root
        >>= traverse (settling app known rest)


{- | 前の結果に加える。前からある、知らない型を含むコミットが、裏書きなどで除外でなくなったら、それを外して初めから計算する。
まれなので、費用は問わない。
-}
reappraise
    :: (Eq violation, Ord permission)
    => Application permission event state violation
    -> Map CommitId (Kept event)
    -> Judge.Evaluation permission state violation
    -> [Footprint permission]
    -> Maybe (Appraised permission state violation)
reappraise app known old new = do
    added <- settling app known new old
    let
        returned = Set.filter (isIn old) (unsettling known (Judge.evaluation (progress added)))
        whole = footprintsIn (Judge.history old) <> new
    if Set.null returned
        then Just added
        else case whole of
            [] -> Nothing
            root : rest -> do
                again <- appraise app known root rest >>= either (const Nothing) Just
                pure
                    again {progress = (progress again) {Judge.changes = changed (Judge.evaluation (progress again))}}
    where
        changed now =
            Map.filter
                (\c -> Judge.was c /= Judge.became c)
                (Map.intersectionWith Judge.Change (Judge.judgements old) (Judge.judgements now))


settling
    :: (Eq violation, Ord permission)
    => Application permission event state violation
    -> Map CommitId (Kept event)
    -> [Footprint permission]
    -> Judge.Evaluation permission state violation
    -> Maybe (Appraised permission state violation)
settling app known new old = go Set.empty
    where
        go out = do
            let
                (gone, left) = setApart out new
            done <- Judge.advance (ruling app) (lookupEntry known) left old
            let
                more = Set.filter (not . isIn old) (unsettling known (Judge.evaluation done))
            if Set.null more then Just $! worked done `seq` Appraised done gone else go (Set.union out more)


isIn :: Judge.Evaluation permission state violation -> CommitId -> Bool
isIn e i = numberOf (Judge.history e) i /= Nothing


-- | 知らない型を含むのに、除外されていないもの。
unsettling
    :: Map CommitId (Kept event) -> Judge.Evaluation permission state violation -> Set CommitId
unsettling known e =
    Map.keysSet
        (Map.filterWithKey (\i k -> strange k /= Nothing && any matters (Judge.judgementOf e i)) known)
    where
        matters = \case
            Unauthorised _ -> False
            BeyondBoundary _ -> False
            _ -> True


-- | 指したものとその子孫と、残り。並びは変えない。
setApart
    :: Set CommitId -> [Footprint permission] -> ([Footprint permission], [Footprint permission])
setApart chosen all' = ([f | f <- all', within f], [f | f <- all', not (within f)])
    where
        within f = Set.member (identity f) spread
        spread = foldl' reach chosen all'
        reach found f
            | any (`Set.member` found) (parentsOf (lineage f)) = Set.insert (identity f) found
            | otherwise = found
