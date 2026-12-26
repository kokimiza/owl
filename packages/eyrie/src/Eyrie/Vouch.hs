{- | 復号したコミットを、親から順に確かめる（設計書 5.3 の 3）。

著者の鍵は、確かめ終えたコミットの登録からだけ引く。使えないものがあれば、その子孫も使わない（EI-1）。
-}
module Eyrie.Vouch
    ( Gathered (..)
    , Vouched (..)
    , Trusted (..)
    , nothingTrusted
    , vouch
    )
where

import Control.Monad (when)
import Data.Bifunctor (first)
import Data.Foldable (traverse_)
import Data.IntSet (IntSet)
import Data.Map.Strict (Map)
import Data.Maybe (isJust, isNothing)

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


-- | すでに確かめてあるもの。開くときは、何もない。
data Trusted event = Trusted {
    isHere :: CommitId -> Bool
    , isStrange :: CommitId -> Bool
    -- ^ 知らない型を含む
    , enrolledBefore :: Map Principal event
    }


nothingTrusted :: Trusted event
nothingTrusted = Trusted (const False) (const False) Map.empty


vouch
    :: Application permission event state violation
    -> RootSecret
    -> Trusted event
    -> Map CommitId Gathered
    -> Vouched permission event
vouch app rootKey before' all' =
    report
        ( go
            (Map.keys (Map.filter Set.null parents))
            parents
            (Vouched Map.empty [] (enrolledBefore before') [])
        )
    where
        parents = Set.filter (not . isHere before') . parentsIn . bodyOf . gathered <$> all'
        children = Map.fromListWith (<>) [(p, [i]) | (i, ps) <- Map.toList parents, p <- Set.toList ps]

        go [] waiting' done = (waiting', done)
        go (i : rest) waiting' done = case maybe (Right done) (accept i done) (Map.lookup i all') of
            Left trouble -> go rest (Map.delete i waiting') done {refused = trouble : refused done}
            Right more -> go (ready <> rest) left more
            where
                below = Map.findWithDefault [] i children
                left = foldl' (flip (Map.adjust (Set.delete i))) (Map.delete i waiting') below
                ready = [c | c <- below, any Set.null (Map.lookup c left)]

        -- 署名を先に確かめる。知らない型を含むだけなら、書いた者は確かなので、分かる所だけを使う
        accept here done (Gathered commit at) = do
            let
                body = bodyOf commit
                read' = interpret app here body
                registered' = Map.union (either (const Map.empty) (enrolments app) read') (registered done)
                enrolling = authorIn here body >>= (`Map.lookup` registered')
                checking message signature = maybe Forged (\e -> checkSignature app e message signature) enrolling
            when (isNothing enrolling) (traverse_ (Left . unknownAuthor here done) (authorIn here body))
            _ <- first (Rejected here) (verify rootKey checking commit)
            (understood, strange') <- case read' of
                Right understood -> Right (understood, Nothing)
                Left unknown ->
                    maybe (Left (NotUnderstood here unknown)) (\o -> Right (o, Just unknown)) (outline here body)
            pure
                done {
                    vouched =
                        Map.insert
                            here
                            (Kept (bodyName body) strange' (entry understood) (length body) at)
                            (vouched done)
                    , footprints = footprint understood : footprints done
                    , registered = registered'
                    }

        -- 知らない型の中に登録があったのかもしれない。偽りとは言わず、読めるようになるのを待つ
        unknownAuthor here done who
            | isStrange before' (enrolledIn who)
                || any (isJust . strange) (Map.lookup (enrolledIn who) (vouched done)) =
                Orphaned here (Set.singleton (enrolledIn who))
            | otherwise = Misplaced here UnknownAuthor

        report (waiting', done) =
            done {refused = refused done <> [Orphaned i missing | (i, missing) <- Map.toList waiting']}
