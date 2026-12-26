{- | 捨てると決めたコミットを、ファイルから除く（設計書 5.8）。

除く順は問わない。先に一覧を書いてあるので、途中で止まって親だけが消えても、開いたときに、残りも捨てる途中のものだと分かる。
-}
module Eyrie.Sweep
    ( sweep
    , sweepWith
    )
where

import Control.Monad (join)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Traversable (for)

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Commit
import Eyrie.Envelopes
import Eyrie.Format.Commit
import Eyrie.Record
import Eyrie.Store


-- | 前に止まった作業の続き。できなければ、警告にとどめる。
sweep
    :: Record permission event state violation
    -> Map Path (Set CommitId)
    -> IO (Done (Record permission event state violation))
sweep r unwanted
    | Map.null unwanted = pure (Done r [])
    | otherwise = do
        ring <- keyRing (custody r)
        done <- exclusively (store r) \w -> runExceptT (sweepWith r ring w unwanted)
        pure (either (Done r . pure . DiscardingUnfinished) (\left -> Done (now left) []) (join done))
    where
        now left = r {files = Map.mapMaybe id (Map.union left (Just <$> files r))}


-- | ファイルごとの、残した大きさ。なくしたものは、ない。
sweepWith
    :: Record permission event state violation
    -> KeyRing
    -> Writer
    -> Map Path (Set CommitId)
    -> ExceptT StoreFailure IO (Map Path (Maybe Int))
sweepWith r ring w unwanted = do
    looked <- for (Map.toList unwanted) \(path, ids) ->
        ExceptT (fetch (store r) path) >>= \case
            Nothing -> pure (path, Nothing, [path])
            Just bytes -> do
                let
                    (envelopes, cut) = envelopesIn path bytes
                left <- concat <$> traverse (keeping ids) envelopes
                case left of
                    -- 欠けたファイルは書き直さない。欠けた跡を消すと、破損に気付けなくなる
                    _ | cut /= Nothing -> pure (path, Just (BS.length bytes), [])
                    [] -> pure (path, Nothing, [path])
                    _ -> do
                        let
                            file = fileOf path left
                        ExceptT (replace w path file)
                        pure (path, Just (BS.length file), [])
    -- まとめたファイルを書き直してから、まとめて消す
    ExceptT (remove w (concat [gone | (_, _, gone) <- looked]))
    pure (Map.fromList [(path, size) | (path, size, _) <- looked])
    where
        keeping ids e =
            lift (openOne ring (label r) e) >>= \case
                Right (Opened _ commit) | Set.member (identityOf commit) ids -> pure []
                _ -> pure [e]
