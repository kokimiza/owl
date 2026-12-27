-- | 届いたが、履歴に入れなかったものの置き場（設計書 5.3）。
module Eyrie.Aside
    ( Aside (..)
    , sorting
    , setAside
    , placeFor
    )
where

import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import Data.Maybe (mapMaybe)
import Data.Set (Set)

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Commit
import Eyrie.Digest
import Eyrie.Name
import Eyrie.Record
import Eyrie.Store
import Eyrie.Weigh


-- | 履歴に入れなかった封筒。
data Aside = Aside {
    waits :: Map Path (ByteString, Held)
    , quarantined :: Map Path ByteString
    , reasons :: [TurnedAway]
    }


instance Semigroup Aside where
    Aside a b c <> Aside a' b' c' = Aside (Map.union a a') (Map.union b b') (c <> c')


instance Monoid Aside where
    mempty = Aside Map.empty Map.empty []


sorting :: ByteString -> Maybe CommitId -> Verdict -> Aside
sorting e i = \case
    Later why ->
        mempty {
            waits = foldMap (\p -> Map.singleton p (e, Held i why (BS.length e))) (placeFor WaitingFile e)
            }
    Never why -> mempty {quarantined = foldMap (`Map.singleton` e) (placeFor RefusedFile e), reasons = [why]}


{- | 保留と隔離を置き、もう一度試して済んだ保留を片付ける。いまの保留と、置かなかった数と、警告を返す。

失敗しても、履歴はもう確定している。どれも、もう一度受け取れる。
-}
setAside
    :: Record s permission event state violation
    -> Writer
    -> Set Path
    -> Aside
    -> IO (Map Path Held, Int, [Warning])
setAside r w retried aside = do
    done <- runExceptT do
        ExceptT (remove w (Set.toList (Map.keysSet over)))
        (held', full) <- ExceptT (putAside w (heldSize <$> still) (fst <$> fresh'))
        turned <- if Map.null (quarantined aside) then pure Map.empty else refusedBefore
        (_, fuller) <- ExceptT (putAside w turned (quarantined aside))
        pure (Map.union still (snd <$> Map.restrictKeys fresh' held'), full + fuller)
    pure case done of
        Left failure -> (waiting r, Map.size fresh' + Map.size (quarantined aside), [AsideUnwritten failure])
        Right (now, left) -> (now, left, [])
    where
        (stayed, came) = Map.partitionWithKey (\path _ -> Map.member path (waiting r)) (waits aside)
        over = Map.withoutKeys (Map.restrictKeys (waiting r) retried) (Map.keysSet stayed)
        still = Map.union (snd <$> stayed) (Map.difference (waiting r) over)
        -- 封をし直しただけの同じコミットで、場所を埋めさせない
        waitingFor = Set.fromList (mapMaybe heldAs (Map.elems still))
        fresh' = Map.filter (all (`Set.notMember` waitingFor) . heldAs . snd) came
        refusedBefore = do
            paths <- found <$> ExceptT (list (store r) Refused)
            Map.fromList
                <$> traverse
                    (\p -> (p,) . maybe 0 BS.length <$> ExceptT (fetch (store r) p))
                    (Set.toList paths)


{- | 前からあるものの大きさを渡し、新しいものを置けるだけ置く。置いたものと、置かなかった件数を返す。

いっぱいなら、新しい方を置かない。送りつけて、前からあるものを押し出せないようにするためである。どれも、もう一度受け取れる。
-}
putAside
    :: Writer -> Map Path Int -> Map Path ByteString -> IO (Either StoreFailure (Set Path, Int))
putAside w already coming = runExceptT (go (Map.size already) (sum already) (Map.toList (Map.difference coming already)))
    where
        go count total = \case
            [] -> pure (Set.empty, 0)
            (path, bytes) : rest
                | count >= mostFiles || total + size > mostBytes -> (+ 1) <$$> go count total rest
                | otherwise -> do
                    -- 失っても、もう一度受け取れる。電源断で消えうることは問わない
                    _ <- ExceptT (createNew w path bytes)
                    (\(put, left) -> (Set.insert path put, left)) <$> go (count + 1) (total + size) rest
                where
                    size = BS.length bytes
        f <$$> act = fmap f <$> act


mostFiles, mostBytes :: Int
mostFiles = 1000
mostBytes = 64 * 1024 * 1024


-- | 同じ封筒は、何度届いても同じ場所になる。
placeFor :: (Name -> Path) -> ByteString -> Maybe Path
placeFor within bytes = within <$> mkName (BS.take 16 (hashFor "eyrie/aside/1" [bytes]))
