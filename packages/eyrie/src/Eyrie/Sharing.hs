{- | 復号したコミットの間で、同じ識別子を一つの値にする（NFR-EYR-014）。

識別子は、親・著者・頼る主体として何度も現れる。復号するたびに別の値ができるので、そのまま持つと、写しから開いたときより
多くのメモリが残る。答えは変わらない。
-}
module Eyrie.Sharing
    ( Seen
    , nothingSeen
    , sharing
    )
where

import Control.Monad.Trans.State.Strict (State, runState, state)
import Data.Map.Strict (Map)
import Data.Set (Set)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Application
import Eyrie.Commit
import Eyrie.Record
import Eyrie.Sketch


newtype Seen = Seen (Map CommitId CommitId)


nothingSeen :: Seen
nothingSeen = Seen Map.empty


type Sharing = State Seen


sharing :: Seen -> Sketch permission event -> (Sketch permission event, Seen)
sharing seen drawn = runState act seen
    where
        act = do
            outlined' <- traverse footprint' (outlined drawn)
            declares' <- each reference (declares (keeping drawn))
            enrolling' <- keyed principal (enrolling drawn)
            signers' <- traverse principal (signers drawn)
            restsOn' <- each one (restsOn drawn)
            pure
                drawn {
                    keeping = (keeping drawn) {declares = declares'}
                    , outlined = outlined'
                    , enrolling = enrolling'
                    , signers = signers'
                    , restsOn = restsOn'
                    }


one :: CommitId -> Sharing CommitId
one i = state \known@(Seen table) -> case Map.lookup i table of
    Just same -> (same, known)
    Nothing -> (i, Seen (Map.insert i i table))


each :: (a -> Sharing a) -> Set a -> Sharing (Set a)
each share = fmap Set.fromDistinctAscList . traverse share . Set.toAscList


keyed :: (k -> Sharing k) -> Map k a -> Sharing (Map k a)
keyed share = fmap Map.fromDistinctAscList . traverse (\(k, a) -> (,a) <$> share k) . Map.toAscList


reference :: ValueRef -> Sharing ValueRef
reference (ValueRef i n) = (`ValueRef` n) <$> one i


principal :: Principal -> Sharing Principal
principal (Principal i n) = (`Principal` n) <$> one i


footprint' :: Footprint permission -> Sharing (Footprint permission)
footprint' (Footprint i line) = Footprint <$> one i <*> lineage' line


lineage' :: Lineage permission -> Sharing (Lineage permission)
lineage' = \case
    Root signed controls -> Root <$> signing signed <*> traverse control controls
    Events parent signed controls -> Events <$> one parent <*> signing signed <*> traverse control controls
    Merge parents -> Merge <$> each one parents
    Resolution parents drops signed -> Resolution <$> each one parents <*> each one drops <*> signing signed
    where
        signing (Signed by with needed) = Signed <$> principal by <*> each principal with <*> keyed principal needed
        control = \case
            Enrol e -> (\old -> Enrol e {succeeds = old}) <$> traverse principal (succeeds e)
            EnrolForOneUse granted -> pure (EnrolForOneUse granted)
            Revoke who -> Revoke <$> principal who
            Withdraw who taken -> (`Withdraw` taken) <$> principal who
            Entrust key to -> Entrust key <$> each recipient to
        recipient = \case
            Enrolled who -> Enrolled <$> principal who
            EnrolledHere n -> pure (EnrolledHere n)
