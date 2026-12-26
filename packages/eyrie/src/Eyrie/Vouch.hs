{- | 復号したコミットを、親から順に確かめる（設計書 5.3 の 3）。

著者の鍵は、確かめ終えたコミットの登録からだけ引く。使えないものがあれば、その子孫も使わない（EI-1）。
-}
module Eyrie.Vouch
    ( Vouched (..)
    , Trusted (..)
    , nothingTrusted
    , vouch
    )
where

import Control.Monad (when)
import Data.Bifunctor (first)
import Data.Foldable (traverse_)
import Data.Map.Strict (Map)
import Data.Maybe (isJust, isNothing)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Application
import Eyrie.Commit
import Eyrie.Format.Commit
import Eyrie.Format.Signature
import Eyrie.History (Defect (..))
import Eyrie.Name
import Eyrie.Record
import Eyrie.Sketch


data Vouched permission event = Vouched {
    vouched :: Map CommitId Kept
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
    -> Map CommitId (Sketch permission event)
    -> Vouched permission event
vouch app rootKey before' all' =
    report
        ( go
            (Map.keys (Map.filter Set.null parents))
            parents
            (Vouched Map.empty [] (enrolledBefore before') [])
        )
    where
        parents = Set.filter (not . isHere before') . restsOn <$> all'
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
        accept here done drawn = do
            let
                registered' = Map.union (enrolling drawn) (registered done)
                enroller = writtenBy drawn >>= (`Map.lookup` registered')
                checking message signature = maybe Forged (\e -> checkSignature app e message signature) enroller
            when (isNothing enroller) (traverse_ (Left . unknownAuthor here done) (writtenBy drawn))
            first (Rejected here) (checkClaim rootKey checking (claim drawn))
            print' <- case (outlined drawn, strange (keeping drawn)) of
                (Just print', _) -> Right print'
                (Nothing, Just unknown) -> Left (NotUnderstood here unknown)
                (Nothing, Nothing) -> Left (Misplaced here UnknownAuthor)
            pure
                done {
                    vouched = Map.insert here (keeping drawn) (vouched done)
                    , footprints = print' : footprints done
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
