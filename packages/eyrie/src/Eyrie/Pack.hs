-- | 小さなファイルをまとめる（設計書 4.4）。
module Eyrie.Pack
    ( pack
    , isPackDue
    , tidy
    , large
    , fullest
    )
where

import Control.Monad (join, unless)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE)
import Data.ByteString (ByteString)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Maybe (catMaybes)
import Data.Set (Set)
import Data.Traversable (for)

import Data.ByteString qualified as BS
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Commit
import Eyrie.Envelopes
import Eyrie.Format.Commit
import Eyrie.History (numberOf)
import Eyrie.Name
import Eyrie.Record
import Eyrie.Store

import Eyrie.Judge qualified as Judge


-- | これより大きいコミットは、一つのファイルのままにする。まとめても読む回数はほとんど減らず、書く量だけが増える。
large :: Int
large = 1024 * 1024


-- | まとめたファイル一つの上限。値を抹消するときは、この全体を書き直す。
fullest :: Int
fullest = 16 * 1024 * 1024


-- | まとめる目安に達したか。いつまとめるかは、利用側が決める。
isPackDue :: Record s permission event state violation -> Bool
isPackDue r = Map.size (small r) >= 256


-- | まだまとめていない、小さなファイル。
small :: Record s permission event state violation -> Map Path Int
small r = Map.filterWithKey (\path size -> isLoose path && size < large) (files r)


isLoose :: Path -> Bool
isLoose = \case
    CommitFile _ -> True
    _ -> False


-- | 一つのファイルに移した、コミットとファイル。
data Moved = Moved {
    destination :: Path
    , size' :: Int
    , moved :: Map CommitId Path
    }


{- | 書き、読み戻して比べ、元を消す。途中で止まると同じコミットが二か所に残るが、同じものなので害はなく、次に開いたときに
元を消す。
-}
pack
    :: Record s permission event state violation
    -> IO (Either StoreFailure (Done (Record s permission event state violation)))
pack r = do
    ring <- ringOf r
    fmap join . exclusively (store r) $ \w -> runExceptT do
        ready <- catMaybes <$> traverse (readable ring) inOrder'
        groups <- for (filter ((> 1) . length) (grouped ready)) \group -> do
            into <- lift (PackFile <$> fresh 16 mkName)
            let
                bytes = fileOf into [envelope | (_, _, envelope) <- group]
            ExceptT (createNew w into bytes) >>= \case
                Created -> pure ()
                AlreadyThere -> throwE (Faulty "name already taken")
                MayVanish failure -> throwE failure
            back <- ExceptT (fetch (store r) into)
            unless (back == Just bytes) do
                ExceptT (remove w [into])
                throwE (Faulty "the file did not read back as written")
            pure (Moved into (BS.length bytes) (Map.fromList [(i, path) | (i, path, _) <- group]))
        lift (cleared w groups)
    where
        inOrder' =
            [ (i, path)
            | (_, i, path) <-
                sortOn
                    (\(n, _, _) -> n)
                    [ (numberOf (Judge.history (calculated r)) i, i, path)
                    | (i, k) <- Map.toList (kept r)
                    , path <- take 1 (Map.keys (Map.intersection (small r) (copies k)))
                    ]
            ]

        -- 排他を取った後の中身を使う。開いた後に値を抹消していれば、抹消した方になる。開けないものは動かさない
        readable ring (i, path) =
            ExceptT (fetch (store r) path) >>= \case
                Nothing -> pure Nothing
                Just envelope ->
                    lift (openOne ring (label r) envelope) >>= \case
                        Right (Opened _ commit) | identityOf commit == i -> pure (Just (i, path, envelope))
                        _ -> pure Nothing

        cleared w groups = do
            let
                old = foldMap (Map.elems . moved) groups
            removed <- remove w old
            let
                packed = foldl' (flip arrive) r groups
            pure
                ( either
                    (Done packed . pure . PackingUnfinished)
                    (const (Done (without (Set.fromList old) packed) []))
                    removed
                )


-- | 上限までで区切る。
grouped :: [(CommitId, Path, ByteString)] -> [[(CommitId, Path, ByteString)]]
grouped = go [] 0
    where
        go current _ [] = [reverse current | not (null current)]
        go current total (x@(_, _, bytes) : rest)
            | null current || total + cost <= fullest - 13 = go (x : current) (total + cost) rest
            | otherwise = reverse current : go [x] cost rest
            where
                cost = BS.length bytes + 4


arrive
    :: Moved -> Record s permission event state violation -> Record s permission event state violation
arrive into r =
    r {
        files = Map.insert (destination into) (size' into) (files r)
        , kept = Map.union (Map.intersectionWith also (moved into) (kept r)) (kept r)
        }
    where
        also path k =
            k {
                copies = Map.insert (destination into) (Map.findWithDefault IntSet.empty path (copies k)) (copies k)
                }


without
    :: Set Path -> Record s permission event state violation -> Record s permission event state violation
without gone r =
    r {
        files = Map.withoutKeys (files r) gone
        , kept = (\k -> k {copies = Map.withoutKeys (copies k) gone}) <$> kept r
        }


-- | まとめたファイルにもあるコミットの、元のファイルを消す。まとめた方に値が足りなければ、消さない。
tidy
    :: Record s permission event state violation -> IO (Done (Record s permission event state violation))
tidy r
    | Set.null left = pure (Done r [])
    | otherwise = do
        done <- exclusively (store r) \w -> runExceptT do
            present <- found <$> ExceptT (list (store r) Packs)
            let
                sure = Set.fromList [path | (path, into) <- doubled, any (`Set.member` present) into]
            ExceptT (remove w (Set.toList sure))
            pure sure
        pure (either (Done r . pure . PackingUnfinished) (\sure -> Done (without sure r) []) (join done))
    where
        left = Set.fromList (map fst doubled)
        doubled =
            [ (path, [p | (p, there) <- packed, covers there held])
            | k <- Map.elems (kept r)
            , let
                (loose, packed) =
                    ( filter (isLoose . fst) (Map.toList (copies k))
                    , filter (not . isLoose . fst) (Map.toList (copies k))
                    )
            , (path, held) <- loose
            , any (\(_, there) -> covers there held) packed
            ]
        covers there held = IntSet.isSubsetOf held there
