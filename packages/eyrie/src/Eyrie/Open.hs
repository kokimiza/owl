-- | 記録を開く（設計書 6.3 の、写しを使わない深さ）。
module Eyrie.Open
    ( openRecord
    , assembled
    , OpenFailure (..)
    )
where

import Control.Monad ((<$!>))
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Maybe (fromMaybe)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Application hiding (aside)
import Eyrie.Appraise
import Eyrie.Commit
import Eyrie.Envelopes
import Eyrie.Erase
import Eyrie.Format.Body
import Eyrie.Format.Commit
import Eyrie.Format.Discards
import Eyrie.Pack
import Eyrie.Record
import Eyrie.Store
import Eyrie.Survey
import Eyrie.Sweep
import Eyrie.Vouch

import Eyrie.Judge qualified as Judge


openRecord
    :: (Eq violation, Ord permission)
    => Application permission event state violation
    -> Custody
    -> Store
    -> IO (Either OpenFailure (Done (Record permission event state violation)))
openRecord app keys at = runExceptT do
    ring <- lift (keyRing keys)
    read' <- survey ring at
    record' <- ExceptT (assembled app keys at read')
    lift (finish read' record')


-- | 途中で止まった作業の続き。できなくても、開いた結果は返す。
finish
    :: Survey
    -> Record permission event state violation
    -> IO (Done (Record permission event state violation))
finish read' opened = do
    settling <-
        if interrupted read'
            then either (pure . LeftUnsettled) (const []) <$> exclusively (store opened) (const (pure ()))
            else pure []
    relabelling <- if labelled read' then pure [] else writeLabel
    Done swept sweeping <- sweep opened leftovers
    Done tidied packing <- tidy swept
    Done erased erasing <- finishErasure tidied
    pure
        ( Done
            erased
            ( settling
                <> relabelling
                <> [DiscardsUnread | null (letGo read')]
                <> sweeping
                <> packing
                <> erasing
                <> [Strays names | names@(_ : _) <- [otherFiles read']]
            )
        )
    where
        -- 一覧にあるのに使えなかったのは、捨てる途中で止まり、親を先に失ったもの
        leftovers =
            Map.fromListWith
                Set.union
                [ (path, Set.singleton i)
                | (i, g) <- Map.toList (Map.withoutKeys (commits read') (Map.keysSet (everyKept opened)))
                , Map.member i (listed (discards opened))
                , path <- Map.keys (places g)
                ]
        writeLabel = do
            wrote <- exclusively (store opened) \w -> replace w Label (labelBytes (label opened))
            pure (either (pure . LabelUnwritten) (const []) (either Left id wrote))


-- | 読んだものから、記録の値を作る。利用側の関数の例外は、失敗にする。
assembled
    :: (Eq violation, Ord permission)
    => Application permission event state violation
    -> Custody
    -> Store
    -> Survey
    -> IO (Either OpenFailure (Record permission event state violation))
assembled app keys at read' =
    either (\CallbackFailed -> Left CallbackThrew) id
        <$> guarding (pure (finished <$!> assemble app keys at read'))


assemble
    :: (Eq violation, Ord permission)
    => Application permission event state violation
    -> Custody
    -> Store
    -> Survey
    -> Either OpenFailure (Record permission event state violation)
assemble app keys at read' = do
    (rootId, rootKey) <- case nonEmpty roots of
        Nothing -> Left (RootMissing (closed read'))
        Just (one :| []) -> Right one
        Just several' -> Left (SeveralRoots (foldMap (Set.singleton . fst) several'))
    let
        checked = vouch app rootKey nothingTrusted (commits read')
        known = vouched checked
    (firstOne, rest) <- case reverse (footprints checked) of
        f : fs | identity f == rootId -> pure (f, fs)
        _ -> Left (RootMissing (refused checked))
    appraised <- case appraise app known firstOne rest of
        Nothing -> Left Inconsistent
        Just (Left defect) -> Left (RootRefused defect)
        Just (Right appraised) -> Right appraised
    let
        judged = Judge.evaluation (progress appraised)
        out = Set.fromList (identity <$> leftOut appraised)
        settled = Map.withoutKeys known out
    pure
        Record {
            application = app
            , custody = keys
            , store = at
            , label = surveyed read'
            , rootOf = rootId
            , secret = rootKey
            , calculated = judged
            , kept = settled
            , enrolled = registered checked
            , files = sizes read'
            , unusable =
                closed read'
                    <> filter (not . isLeftover) (refused checked)
                    <> [Misplaced i defect | (i, defect) <- Map.toList (Judge.refusedEntry (progress appraised))]
            , unread = [(f, k) | f <- leftOut appraised, Just k <- [Map.lookup (identity f) known]]
            , waiting = stillNeeding (`Map.member` known) <$> undecided read'
            , erasures = declared app judged settled
            , discards = remembered
            }
    where
        remembered = fromMaybe noDiscards (letGo read')
        isLeftover = \case
            Orphaned i _ -> Map.member i (listed remembered)
            _ -> False
        roots =
            [ (i, rootKey)
            | (i, g) <- Map.toList (commits read')
            , RootBody rootKey _ _ _ <- [bodyContent (bodyOf (gathered g))]
            ]
