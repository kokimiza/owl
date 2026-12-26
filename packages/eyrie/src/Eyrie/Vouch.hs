{- | 復号したコミットを、親から順に確かめる（設計書 5.3 の 3）。

著者の鍵は、確かめ終えたコミットの登録からだけ引く。使えないものがあれば、その子孫も使わない（EI-1）。
-}
module Eyrie.Vouch
    ( Gathered (..)
    , Vouched (..)
    , vouch
    )
where

import Control.Monad (when)
import Data.Bifunctor (first)
import Data.IntSet (IntSet)
import Data.Map.Strict (Map)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Application
import Eyrie.Commit
import Eyrie.Format.Body
import Eyrie.Format.Commit
import Eyrie.Format.Signature
import Eyrie.History (Defect (..))
import Eyrie.Interpret
import Eyrie.Name
import Eyrie.Record
import Eyrie.Store


data Gathered = Gathered {
    gathered :: Commit Unverified
    , places :: Map Path IntSet
    }


data Vouched permission event = Vouched {
    vouched :: Map CommitId (Kept event)
    , footprints :: [Footprint permission]
    -- ^ 新しい順。親は必ず後にある
    , registered :: Map Principal event
    , refused :: [Trouble]
    }


vouch
    :: Application permission event state violation
    -> RootSecret
    -> Map CommitId Gathered
    -> Vouched permission event
vouch app rootKey all' = report (go (Map.keys (Map.filter Set.null parents)) parents (Vouched Map.empty [] Map.empty []))
    where
        parents = parentsIn . bodyOf . gathered <$> all'
        children = Map.fromListWith (<>) [(p, [i]) | (i, ps) <- Map.toList parents, p <- Set.toList ps]

        go [] waiting done = (waiting, done)
        go (i : rest) waiting done = case maybe (Right done) (accept i done) (Map.lookup i all') of
            Left trouble -> go rest (Map.delete i waiting) done {refused = trouble : refused done}
            Right more -> go (ready <> rest) waiting' more
            where
                below = Map.findWithDefault [] i children
                waiting' = foldl' (flip (Map.adjust (Set.delete i))) (Map.delete i waiting) below
                ready = [c | c <- below, any Set.null (Map.lookup c waiting')]

        accept here done (Gathered commit at) = do
            understood <- first (NotUnderstood here) (interpret app here (bodyOf commit))
            let
                registered' = Map.union (enrolments app understood) (registered done)
                writtenBy = author <$> signedBy (lineage (footprint understood))
                checking message signature =
                    maybe
                        Forged
                        (\enrolling -> checkSignature app enrolling message signature)
                        (writtenBy >>= (`Map.lookup` registered'))
            when (any (`Map.notMember` registered') writtenBy) (Left (Misplaced here UnknownAuthor))
            _ <- first (Rejected here) (verify rootKey checking commit)
            pure
                done {
                    vouched =
                        Map.insert
                            here
                            (Kept (bodyName (bodyOf commit)) (entry understood) (length (bodyOf commit)) at)
                            (vouched done)
                    , footprints = footprint understood : footprints done
                    , registered = registered'
                    }

        report (waiting, done) = done {refused = refused done <> [Orphaned i missing | (i, missing) <- Map.toList waiting]}
