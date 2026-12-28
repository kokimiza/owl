-- | 履歴に入れずに置いた写しから、抹消した値を探して消す（設計書 4.5、11.8）。
module Eyrie.Lingering
    ( clearLingering
    )
where

import Control.Monad (join, unless)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.Either (partitionEithers)
import Data.Maybe (catMaybes)

import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Envelopes
import Eyrie.Format.Commit
import Eyrie.Format.Envelope
import Eyrie.Interpret
import Eyrie.Record
import Eyrie.Store


{- | 抹消した値のある写しは、ファイルごと消す。同じ記録は、もう履歴にあるためである。

封筒の見出しにある名前は、暗号化していない。その名前が抹消した記録と同じものだけを開く。開けなければ、値が残っているかもしれないと
数で知らせる。見出しの名前を書き換えた写しは見つけられないが、封筒を開くときに見出しも確かめるので、履歴には入らない。
-}
clearLingering
    :: Record s permission event state violation -> IO (Done (Record s permission event state violation))
clearLingering r
    | Map.null wanted = pure (Done r [])
    | otherwise = do
        ring <- ringOf r
        done <- runExceptT do
            paths <- foldMap (Set.toList . found) <$> traverse (ExceptT . list (store r)) [Waiting, Refused]
            (unopened, holding) <- partitionEithers . catMaybes <$> traverse (inspected ring) paths
            unless (null holding) (ExceptT (join <$> exclusively (store r) (`remove` holding)))
            pure (length unopened, holding)
        pure case done of
            Left failure -> Done r [ErasureUnfinished (Just failure)]
            Right (unopened, holding) ->
                Done
                    r {waiting = Map.withoutKeys (waiting r) (Set.fromList holding)}
                    [ErasureUnchecked unopened | unopened > 0]
    where
        wanted = Map.restrictKeys (erasedNumbers (erasures r)) (Map.keysSet (everyKept r))
        names = Set.fromList (named <$> Map.elems (Map.restrictKeys (everyKept r) (Map.keysSet wanted)))
        inspected ring path =
            ExceptT (fetch (store r) path) >>= \case
                Just bytes
                    | Right header <- readHeader bytes
                    , Set.member (headerName header) names -> do
                        lift (openOne ring (label r) bytes) >>= \case
                            Right (Opened _ commit)
                                | holdsErased commit -> pure (Just (Right path))
                                | otherwise -> pure Nothing
                            _ -> pure (Just (Left ()))
                _ -> pure Nothing
        holdsErased commit =
            maybe
                False
                (not . IntSet.disjoint (valuesHeld (bodyOf commit)))
                (Map.lookup (identityOf commit) wanted)
