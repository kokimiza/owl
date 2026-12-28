{- | 復号したコミットを、親から順に確かめる（設計書 5.3 の 3）。

署名を確かめる鍵は、確かめ終えたコミットの登録からだけ引く。使えないものがあれば、その子孫も使わない（EI-1）。
-}
module Eyrie.Vouch
    ( Vouched (..)
    , Trusted (..)
    , nothingTrusted
    , vouch
    )
where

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
    report (go [] [one | one@(_, drawn) <- Map.toList all', all (isHere before') (restsOn drawn)] start)
    where
        start = Vouched Map.empty [] (enrolledBefore before') []

        children =
            Map.fromListWith
                (<>)
                [ (p, [one])
                | one@(_, drawn) <- Map.toList all'
                , p <- Set.toList (restsOn drawn)
                , not (isHere before' p)
                ]

        -- 子は、最後の親を確かめ終えたときに、ちょうど一度だけ加わる
        go turned [] done = (Map.fromList turned, done)
        go turned ((i, drawn) : rest) done = case accept i done drawn of
            Left trouble -> go ((i, trouble) : turned) rest done
            Right more ->
                go
                    turned
                    ( [ one
                      | one@(_, child) <- Map.findWithDefault [] i children
                      , all (isSettled more) (restsOn child)
                      ]
                        <> rest
                    )
                    more

        isSettled done p = Map.member p (vouched done) || isHere before' p

        -- 署名を先に確かめる。知らない型を含むだけなら、書いた者は確かなので、分かる所だけを使う
        accept here done drawn = do
            let
                registered' = Map.union (enrolling drawn) (registered done)
                checking who message signature
                    | isUnread who = Genuine
                    | otherwise =
                        maybe Forged (\e -> checkSignature app e message signature) (Map.lookup who registered')
                -- 知らない型を含むなら、このコミットの登録も読めない。効かせないので、その連名は確かめずに進む。読める版で
                -- 開けば、すべてを確かめ直す
                isUnread who =
                    enrolledIn who == here
                        && Map.notMember who registered'
                        && isJust (strange (keeping drawn))
                        && isNothing (rootly drawn)
            traverse_
                (Left . unknownSigner here done)
                (filter (\who -> Map.notMember who registered' && not (isUnread who)) (signers drawn))
            traverse_ (first (Rejected here) . checkClaim rootKey checking) (claim drawn)
            print' <- case (outlined drawn, strange (keeping drawn)) of
                (Just print', _) -> Right print'
                (Nothing, Just unknown) -> Left (NotUnderstood here unknown)
                (Nothing, Nothing) -> Left (Misplaced here UnknownSigner)
            pure
                done {
                    vouched = Map.insert here (keeping drawn) (vouched done)
                    , footprints = print' : footprints done
                    , registered = registered'
                    }

        -- 知らない型の中に登録があったのかもしれない。偽りとは言わず、読めるようになるのを待つ
        unknownSigner here done who
            | isStrange before' (enrolledIn who)
                || any (isJust . strange) (Map.lookup (enrolledIn who) (vouched done)) =
                Orphaned here (Set.singleton (enrolledIn who))
            | otherwise = Misplaced here UnknownSigner

        report (turned, done) =
            done {
                refused =
                    Map.elems turned
                        <> [ Orphaned i (Set.filter (not . isSettled done) (restsOn drawn))
                           | (i, drawn) <- Map.toList (Map.difference (Map.difference all' (vouched done)) turned)
                           ]
                }
