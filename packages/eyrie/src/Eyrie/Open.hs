-- | 記録を開く（設計書 6.3 の、写しを使わない深さ）。
module Eyrie.Open
    ( openRecord
    , OpenFailure (..)
    )
where

import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Application
import Eyrie.Commit
import Eyrie.Envelopes
import Eyrie.Erase
import Eyrie.Format.Body
import Eyrie.Format.Commit
import Eyrie.Pack
import Eyrie.Record
import Eyrie.Store
import Eyrie.Survey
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
    record' <- ExceptT (assemble app keys at read')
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
    Done tidied packing <- tidy opened
    Done erased erasing <- finishErasure tidied
    pure
        ( Done
            erased
            ( settling
                <> relabelling
                <> packing
                <> erasing
                <> [Strays names | names@(_ : _) <- [otherFiles read']]
            )
        )
    where
        writeLabel = do
            wrote <- exclusively (store opened) \w -> replace w Label (labelBytes (label opened))
            pure (either (pure . LabelUnwritten) (const []) (either Left id wrote))


assemble
    :: (Eq violation, Ord permission)
    => Application permission event state violation
    -> Custody
    -> Store
    -> Survey
    -> IO (Either OpenFailure (Record permission event state violation))
assemble app keys at read' = runExceptT do
    (rootId, rootKey) <- case nonEmpty roots of
        Nothing -> throwE (RootMissing (closed read'))
        Just (one :| []) -> pure one
        Just several' -> throwE (SeveralRoots (foldMap (Set.singleton . fst) several'))
    let
        checked = vouch app rootKey (commits read')
    (firstOne, rest) <- case reverse (footprints checked) of
        f : fs | identity f == rootId -> pure (f, fs)
        _ -> throwE (RootMissing (refused checked))
    let
        reading' = lookupEntry (vouched checked)
    attempted <- lift . guarding . pure $ do
        begun <- Judge.evaluate (ruling app) reading' firstOne
        traverse (\e -> Judge.advance (ruling app) reading' rest e >>= \p -> pure $! worked p) begun
    progress <- case attempted of
        Left CallbackFailed -> throwE CallbackThrew
        Right Nothing -> throwE Inconsistent
        Right (Just (Left defect)) -> throwE (RootRefused defect)
        Right (Just (Right progress)) -> pure progress
    pure
        Record {
            application = app
            , custody = keys
            , store = at
            , label = surveyed read'
            , rootOf = rootId
            , secret = rootKey
            , calculated = Judge.evaluation progress
            , kept = vouched checked
            , enrolled = registered checked
            , files = sizes read'
            , unusable =
                closed read'
                    <> refused checked
                    <> [Misplaced i defect | (i, defect) <- Map.toList (Judge.refusedEntry progress)]
            , erasures = declared app (Judge.evaluation progress) (vouched checked)
            }
    where
        roots =
            [ (i, rootKey)
            | (i, g) <- Map.toList (commits read')
            , RootBody rootKey _ _ _ <- [bodyContent (bodyOf (gathered g))]
            ]
