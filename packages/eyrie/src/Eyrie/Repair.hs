-- | 正しいコミットを受け取った後で、壊れたファイルと、足りない値を直す（FR-EYR-101、設計書 4.6）。
module Eyrie.Repair
    ( spoiled
    , withoutSpoiled
    , fillIn
    )
where

import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..))
import Data.Foldable (traverse_)
import Data.IntSet (IntSet)
import Data.Map.Strict (Map)
import Data.Maybe (catMaybes)
import Data.Set (Set)

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Commit
import Eyrie.Envelopes
import Eyrie.Failure
import Eyrie.Format.Commit
import Eyrie.Format.Envelope
import Eyrie.Name
import Eyrie.Record
import Eyrie.Store


-- | 中身が壊れたファイル。新しい版のものと、別の記録のものは、壊れていないので含まない。
spoiled :: Record permission event state violation -> Set Path
spoiled r = Set.fromList [path | Unreadable path reason <- unusable r, isSpoiled reason]


isSpoiled :: Unreadable -> Bool
isSpoiled = \case
    Newer _ -> False
    OtherRecord -> False
    _ -> True


{- | まとめたファイルから、壊れた封筒のうち、正しいものを別に持っているものだけを除く。途中で切れたファイルは直さない。何を
失ったかが分からないので、欠けた跡を残す。
-}
withoutSpoiled
    :: Record permission event state violation
    -> Writer
    -> Set Name
    -> Set Path
    -> ExceptT StoreFailure IO ()
withoutSpoiled r w sound = traverse_ mend
    where
        mend path = do
            ring <- lift (keyRing (custody r))
            ExceptT (fetch (store r) path) >>= \case
                Just bytes
                    | (envelopes, Nothing) <- envelopesIn path bytes
                    , isPacked path -> do
                        left <- catMaybes <$> lift (traverse (sound' ring) envelopes)
                        if length left == length envelopes
                            then pure ()
                            else ExceptT (replace w path (fileOf path left))
                _ -> pure ()
        isPacked = \case
            PackFile _ -> True
            _ -> False
        sound' ring envelope =
            openOne ring (label r) envelope >>= \case
                Right (Illegible reason)
                    | isSpoiled reason
                    , Right header <- readHeader envelope
                    , Set.member (headerName header) sound ->
                        pure Nothing
                _ -> pure (Just envelope)


-- | 手元で中身のない値を、届いた同じコミットから補う。変わったファイルの大きさと、補ったものを返す。
fillIn
    :: Record permission event state violation
    -> Writer
    -> Map CommitId (Commit Unverified, IntSet)
    -> ExceptT StoreFailure IO (Map Path Int, Map CommitId IntSet)
fillIn r w gained
    | Map.null gained = pure (Map.empty, Map.empty)
    | otherwise = do
        ring <- lift (keyRing (custody r))
        done <-
            traverse
                (one ring)
                (Set.toList (foldMap (Map.keysSet . copies) (Map.restrictKeys (everyKept r) (Map.keysSet gained))))
        pure (Map.fromList (foldMap fst done), Map.unions (map snd done))
    where
        names = Set.fromList (map named (Map.elems (Map.restrictKeys (everyKept r) (Map.keysSet gained))))
        one ring path =
            ExceptT (fetch (store r) path) >>= \case
                Just bytes | (envelopes, Nothing) <- envelopesIn path bytes -> do
                    (seen, rewritten) <-
                        lift (unzip <$> traverse (resealed ring (label r) (`Set.member` names) filled) envelopes)
                    let
                        file = fileOf path rewritten
                    if rewritten == envelopes then pure () else ExceptT (replace w path file)
                    pure
                        ( [(path, BS.length file)]
                        , Map.map snd (Map.restrictKeys gained (Set.fromList (catMaybes seen)))
                        )
                _ -> pure ([], Map.empty)
        filled commit = do
            (other, _) <- Map.lookup (identityOf commit) gained
            pure (filledFrom other commit)
