{- | 確かめ終えたコミットの写し（設計書 6.2、FR-EYR-129）。

正本ではない。消しても、合わなくても、元のファイルから作り直せる。だから、ここでの失敗は、どれも記録を開けない理由にしない。
-}
module Eyrie.Copy
    ( Copyist (..)
    , copyistFor
    , Shelved (..)
    , readCopies
    , Candidate (..)
    , matching
    , sourceHash
    , Wanting (..)
    , writeCopies
    , discardCopies
    , filesOfCopy
    )
where

import Control.Exception (evaluate)
import Control.Monad (guard, unless)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE)
import Data.ByteString (ByteString)
import Data.Foldable (find, sequenceA_)
import Data.Map.Strict (Map)
import Data.Maybe (catMaybes)
import Data.Set (Set)

import Data.IntMap.Strict qualified as IntMap
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Application
import Eyrie.Commit
import Eyrie.Copy.Layout
import Eyrie.Digest
import Eyrie.Envelopes
import Eyrie.Format.Commit
import Eyrie.Format.Envelope
import Eyrie.Interpret (plainsIn)
import Eyrie.Name
import Eyrie.Record
import Eyrie.Sketch
import Eyrie.Store


-- | 写しを読み書きするのに要るもの。どれかがなければ、写しは使わない。
data Copyist permission event = Copyist {
    codec :: FastCodec permission event
    , deskKey :: DeviceKey
    , shelf :: Store
    , ofRecord :: RecordName
    , known :: Methods
    -- ^ 計算できるダイジェストの方式
    }


copyistFor
    :: Application permission event state violation
    -> DeviceKey
    -> Store
    -> RecordName
    -> Maybe (Copyist permission event)
copyistFor app key at name = (\fast -> Copyist fast key at name (methods (digests app))) <$> copying app


-- | 元のファイル一つについての、写しの中身。
data Candidate permission event = Candidate {
    inCopy :: !Name
    , cover :: !Cover
    , sketches :: !(Map CommitId (Sketch permission event))
    }


data Shelved permission event = Shelved {
    candidates :: Map Path [Candidate permission event]
    , unreadable :: Set Path
    -- ^ 読めなかったもの、ファイルがそろっていないもの、古い版のもの
    }


-- | 置いてある写しを、すべて読む。
readCopies
    :: Ord permission => Copyist permission event -> IO (Either StoreFailure (Shelved permission event))
readCopies c = runExceptT do
    there <- found <$> ExceptT (list (shelf c) Local)
    read' <- traverse (\path -> (path,) <$> one there path) [p | p@(IndexFile _) <- Set.toList there]
    let
        used = Set.unions [filesOfCopy name | (IndexFile name, Just _) <- read']
    pure
        (Shelved (Map.fromListWith (<>) (concat (catMaybes (map snd read')))) (Set.difference there used))
    where
        one there = \case
            IndexFile name | Set.member (BodiesFile name) there -> do
                bytes <- ExceptT (fetch (shelf c) (IndexFile name))
                -- 利用側の読み方が例外を投げても、写しがないものとして開く
                lift . fmap (either (\CallbackFailed -> Nothing) id) . guarding . pure $ do
                    content <- bytes >>= openCopy ForCopyIndex (deskKey c) (ofRecord c) name
                    index <- unpackIndex (codec c) (known c) content
                    guard (ValuesFile name `Set.member` there || PackFile name `Map.notMember` covers index)
                    pure $! split name index
            _ -> pure Nothing
        split name index =
            [ (path, [Candidate name covering (Map.findWithDefault Map.empty path within)])
            | (path, covering) <- Map.toList (covers index)
            ]
            where
                -- 同じコミットが二つのファイルにあれば、それぞれに置く
                within =
                    Map.fromListWith
                        Map.union
                        [ (path, Map.singleton i s {keeping = (keeping s) {copies = Map.singleton path held}})
                        | (i, s) <- Map.toList (drawn index)
                        , (path, held) <- Map.toList (copies (keeping s))
                        ]


matching :: ByteString -> [Candidate permission event] -> Maybe (Candidate permission event)
matching hash = find ((== hash) . coveredHash . cover)


-- | 元のファイルの、変わっていないことを確かめるためのハッシュ。
sourceHash :: ByteString -> ByteString
sourceHash = hashFor "eyrie/copy-source/1" . pure


-- | 写しのないファイル。読んだときのハッシュと、確かめ終えた中身。
data Wanting permission event = Wanting {
    readAs :: Cover
    , holds :: Map CommitId (Sketch permission event)
    }


{- | 写しのないファイルの分を書く。排他は、一組ごとに取る。長い履歴の写しを初めて作る間に、ほかの書き手を待たせ続けないため。

元のファイルは、排他の中で読み直し、確かめたときと同じだと分かったものだけを写す。値の抹消などで書き直されていたら、写さない。
途中で失敗したら、そこでやめる。
-}
writeCopies
    :: Ord permission
    => Application permission event state violation
    -> Copyist permission event
    -> KeyRing
    -> Map Path (Wanting permission event)
    -> IO (Map Path Name, Maybe StoreFailure)
writeCopies app c ring wanting = go Map.empty (groups (coveredSize . readAs <$> wanting))
    where
        go done = \case
            [] -> pure (done, Nothing)
            group : rest ->
                notCallback (either Left id <$> exclusively (shelf c) (runExceptT . written group)) >>= \case
                    Left failure -> pure (done, Just failure)
                    Right more -> (go $! Map.union more done) rest

        written group w = do
            taken <- catMaybes <$> traverse again group
            name <- case group of
                [PackFile name] -> pure name
                _ -> lift (fresh 16 mkName)
            let
                entries = Map.unions [Map.map fst read' | (_, read') <- taken]
                values = Map.filter (not . IntMap.null) (Map.unions [Map.map snd read' | (_, read') <- taken])
                chosen = Map.restrictKeys wanting (Set.fromList (map fst taken))
                index = packIndex (codec c) (readAs <$> chosen) (Map.unionsWith together (holds <$> Map.elems chosen))
            unless (null taken) do
                put w ForCopyBodies name (BodiesFile name) (packBodies (codec c) entries)
                -- まとめたファイルの値だけを置く。置き換える前に、保存先が必ず消すからである
                sequenceA_
                    [put w ForCopyValues name (ValuesFile name) (packValues values) | [PackFile _] <- [group]]
                -- 索引を後に書く。索引があれば、ほかもある
                put w ForCopyIndex name (IndexFile name) index
            -- 並べたものを、次の組へ進む前に手放す
            pure $! Map.fromList [(path, name) | (path, _) <- taken]

        put w purpose name path content = do
            nonce <- lift (fresh 24 mkNonce)
            sealed <- lift (guarding (evaluate (sealCopy purpose (deskKey c) (ofRecord c) name nonce content)))
            case sealed of
                Right (Just bytes) -> ExceptT (jot w path bytes)
                Right Nothing -> throwE (Faulty "the cipher refused")
                Left CallbackFailed -> throwE (Faulty "the codec threw")

        -- 一つずつ並べて、本文を手放す
        composed envelope =
            openOne ring (ofRecord c) envelope >>= \case
                Right (Opened _ commit) -> do
                    let
                        i = identityOf commit
                        held = plainsIn (bodyOf commit)
                    entry' <- guarding (traverse (evaluate . packEntry (codec c)) (entryOf app i commit))
                    pure ((i,) . (,held) <$> either (\CallbackFailed -> Nothing) Just entry')
                _ -> pure Nothing

        again path =
            ExceptT (fetch (shelf c) path) >>= \case
                Just bytes
                    | Just one <- Map.lookup path wanting
                    , sourceHash bytes == coveredHash (readAs one) -> do
                        read' <- lift (traverse composed (fst (envelopesIn path bytes)))
                        let
                            entries = Map.fromList (catMaybes read')
                        pure
                            ( (path, Map.mapMaybe (\(e, held) -> (,held) <$> e) entries)
                                <$ guard (Map.keysSet (holds one) == Map.keysSet entries)
                            )
                _ -> pure Nothing


{- | まとめたファイルは一つずつ。まとめていないものは、いくつかを合わせる。一件ごとに写しを作ると、読む数が減らない。少ししか
なければ、写しを作らず、開くたびに復号する。
-}
groups :: Map Path Int -> [[Path]]
groups wanting =
    map pure packed <> if length loose >= fewest || sum sizes >= heavy then bundled [] 0 loose else []
    where
        (packed, loose) = (filter isPacked (Map.keys wanting), filter (not . isPacked) (Map.keys wanting))
        sizes = [Map.findWithDefault 0 p wanting | p <- loose]
        isPacked = \case
            PackFile _ -> True
            _ -> False
        bundled run total = \case
            [] -> [run | not (null run)]
            p : rest
                | not (null run) && (length run >= 256 || total + size > 16 * heavy) -> run : bundled [p] size rest
                | otherwise -> bundled (p : run) (total + size) rest
                where
                    size = Map.findWithDefault 0 p wanting


-- | この数か、この大きさから、まとめていないファイルの写しを作る。
fewest, heavy :: Int
fewest = 32
heavy = 1024 * 1024


-- | 一つの写しが置くファイル。
filesOfCopy :: Name -> Set Path
filesOfCopy name = Set.fromList [IndexFile name, BodiesFile name, ValuesFile name]


-- | 使わなくなった写しを消す。
discardCopies :: Store -> Set Path -> IO (Maybe StoreFailure)
discardCopies at old
    | Set.null old = pure Nothing
    | otherwise =
        notCallback
            (either Just (either Just (const Nothing)) <$> exclusively at (\w -> remove w (Set.toList old)))
