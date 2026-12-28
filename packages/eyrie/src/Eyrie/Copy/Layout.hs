{- | 写しの中身の並べ方（設計書 6.2）。

索引には、確かめ終えたコミットの、本文を除いた分を置く。本文の写しには、規則に渡す中身を置く。同じ識別子と、
同じ権限の組は、一度だけ書き、番号で指す。読んだときに、同じ値を共有するためでもある。

抹消できる値の中身は、三つ目のファイルに分ける。採否の計算では読まない。
-}
module Eyrie.Copy.Layout
    ( Index (..)
    , Cover (..)
    , packIndex
    , unpackIndex
    , Bodies (..)
    , Composed
    , packEntry
    , packBodies
    , unpackBodies
    , unpackEntry
    , packValues
    , unpackValues
    )
where

import Control.Monad (guard, (<$!>))
import Control.Monad.Trans.State.Strict (State, runState, state)
import Data.ByteString (ByteString)
import Data.IntMap.Strict (IntMap)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)
import Data.Void (absurd)

import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LBS
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Application
import Eyrie.Commit
import Eyrie.Digest
import Eyrie.Document (Plain)
import Eyrie.Format.Compact
import Eyrie.Name
import Eyrie.Record
import Eyrie.Sketch
import Eyrie.Store


-- | 写した元のファイル。大きさと、読んだときのハッシュ。
data Cover = Cover {
    coveredSize :: !Int
    , coveredHash :: !ByteString
    }
    deriving stock (Eq, Show)


data Index permission event = Index {
    covers :: !(Map Path Cover)
    , drawn :: !(Map CommitId (Sketch permission event))
    }


{- | 写しの形式の版。並べ方だけでなく、確かめ方や、本文から足跡を作る計算を変えたときも変える。利用側の版は、利用側が
'codecVersion' で刻む。どちらかが違えば、使わない。
-}
layout :: Text
layout = "eyrie/copy/6"


stamped :: FastCodec permission event -> Packed -> ByteString
stamped codec content =
    LBS.toStrict
        (Builder.toLazyByteString (packText layout <> packText (codecVersion codec) <> content))


unstamped :: FastCodec permission event -> Unpacking a -> ByteString -> Maybe a
unstamped codec act = unpacked do
    ours <- unpackText
    theirs <- unpackText
    orUnfit (guard (ours == layout && theirs == codecVersion codec))
    act


-- | 識別子と権限の組に、出てきた順の番号を付ける。
type Numbering permission = State (Seen permission)


data Seen permission = Seen {
    seenIds :: !(Map CommitId Int)
    , seenGrants :: !(Map (Set permission) Int)
    }


numbering :: CommitId -> Numbering permission Packed
numbering i = state \seen -> (\ids -> seen {seenIds = ids}) <$> numberIn (seenIds seen) i


-- | 権限の組。種類は端末や利用者の数ほどしかないが、すべての記録が持つ。
permissions :: Ord permission => Set permission -> Numbering permission Packed
permissions granted = state \seen -> (\grants' -> seen {seenGrants = grants'}) <$> numberIn (seenGrants seen) granted


numberIn :: Ord k => Map k Int -> k -> (Packed, Map k Int)
numberIn seen k = case Map.lookup k seen of
    Just n -> (packWhole n, seen)
    Nothing -> (packWhole (Map.size seen), Map.insert k (Map.size seen) seen)


withTable :: Numbering permission Packed -> Packed
withTable act = packMany packId (inOrder (seenIds seen)) <> content
    where
        (content, seen) = numbered act


numbered :: Numbering permission a -> (a, Seen permission)
numbered act = runState act (Seen Map.empty Map.empty)


inOrder :: Map k Int -> [k]
inOrder = map fst . sortOn snd . Map.toList


type Look a = Int -> Unpacking a


unpackTable :: Unpacking (Look CommitId)
unpackTable = lookingIn <$> unpackMany unpackId


{- | 計算できない方式の識別子が一つでもあれば、読まない。

写しがなければ、そのコミットは履歴に入らず、待つ。写しから入れると、写しの有無で答えが変わる（FR-EYR-108、129）。
本文は、索引を読めたときだけ使うので、索引で確かめれば足りる。
-}
unpackKnownTable :: Methods -> Unpacking (Look CommitId)
unpackKnownTable known = do
    ids <- unpackMany unpackId
    orUnfit (guard (all ((`Map.member` known) . digestName) ids))
    pure (lookingIn ids)


lookingIn :: [a] -> Look a
lookingIn items = orUnfit . (`IntMap.lookup` table)
    where
        !table = IntMap.fromDistinctAscList (zip [0 ..] items)


many' :: (a -> Numbering permission Packed) -> [a] -> Numbering permission Packed
many' one items = (packWhole (length items) <>) . mconcat <$> traverse one items


packIndex
    :: Ord permission
    => FastCodec permission event -> Map Path Cover -> Map CommitId (Sketch permission event) -> ByteString
packIndex codec covering sketches =
    stamped
        codec
        ( packMany source (Map.toAscList covering)
            <> packMany packId (inOrder (seenIds seen))
            <> packMany (packMany (packBytes . built . packPermission codec)) (inOrder (seenGrants seen))
            <> content
        )
    where
        (content, seen) = numbered (many' one (Map.toAscList sketches))
        source (path, cover) = packSource path <> packWhole (coveredSize cover) <> packBytes (coveredHash cover)
        places = Map.fromList (zip (Map.keys covering) [0 ..])
        one (i, s) = do
            let
                k = keeping s
            here <- numbering i
            print' <- packMaybe id <$> traverse (packLineage . lineage) (outlined s)
            declared' <- many' reference (Set.toAscList (declares k))
            pure
                ( here
                    <> packBytes (nameBytes (named k))
                    <> print'
                    <> declared'
                    <> packWhole (valueCount k)
                    <> packMany
                        (\(at, held) -> packWhole at <> packMany packWhole (IntSet.toAscList held))
                        [(at, held) | (path, held) <- Map.toList (copies k), Just at <- [Map.lookup path places]]
                    <> packMany
                        (\(who, e) -> packWhole (enrolledAt who) <> packBytes (built (packEvent codec e)))
                        (Map.toAscList (enrolling s))
                    <> packMaybe (packBytes . rootSecretBytes) (rootly s)
                )


unpackIndex
    :: Ord permission
    => FastCodec permission event -> Methods -> ByteString -> Maybe (Index permission event)
unpackIndex codec known = unstamped codec do
    sources <- unpackMany ((,) <$> unpackSource <*> (Cover <$> unpackWhole <*> unpackBytes))
    look <- unpackKnownTable known
    granted <-
        lookingIn
            <$> unpackMany (Set.fromList <$> unpackMany (unpackSlice >>= orUnfit . unpackPermission codec))
    let
        paths = IntMap.fromList (zip [0 ..] (map fst sources))
        one = do
            i <- unpackWhole >>= look
            name <- unpackBytes >>= orUnfit . mkName
            line <- unpackMaybe (unpackLineage look granted)
            declared' <- Set.fromDistinctAscList <$> unpackMany (unpackReference look)
            count <- unpackWhole
            at <-
                Map.fromList <$> unpackMany do
                    path <- unpackWhole >>= orUnfit . (`IntMap.lookup` paths)
                    (path,) . IntSet.fromDistinctAscList <$!> unpackMany unpackWhole
            enrolling' <-
                Map.fromDistinctAscList <$> unpackMany do
                    n <- unpackWhole
                    (Principal i n,) <$> (unpackSlice >>= orUnfit . unpackEvent codec)
            rootly' <- unpackMaybe (unpackBytes >>= orUnfit . rootSecret)
            pure
                ( i
                , Sketch {
                    keeping = Kept name Nothing declared' count at
                    , outlined = Footprint i <$!> line
                    , enrolling = enrolling'
                    , signers = foldMap (\signed -> author signed : Set.toAscList (cosigners signed)) (line >>= signedBy)
                    , restsOn = foldMap (Set.fromList . parentsOf) line
                    , rootly = rootly'
                    , claim = Nothing
                    }
                )
    Index (Map.fromList sources) . Map.fromList <$!> unpackMany one


packSource :: Path -> Packed
packSource = \case
    PackFile name -> packWhole 1 <> packBytes (nameBytes name)
    CommitFile name -> packWhole 0 <> packBytes (nameBytes name)
    -- コミットを置かないファイルは写さない。読むときに断られる
    _ -> packWhole 2


unpackSource :: Unpacking Path
unpackSource =
    unpackWhole >>= \case
        0 -> CommitFile <$> name
        1 -> PackFile <$> name
        _ -> unfit
    where
        name = unpackBytes >>= orUnfit . mkName


reference :: ValueRef -> Numbering permission Packed
reference (ValueRef i n) = (<> packWhole n) <$> numbering i


unpackReference :: Look CommitId -> Unpacking ValueRef
unpackReference look = ValueRef <$> (unpackWhole >>= look) <*> unpackWhole


principal :: Principal -> Numbering permission Packed
principal (Principal i n) = (<> packWhole n) <$> numbering i


unpackPrincipal :: Look CommitId -> Unpacking Principal
unpackPrincipal look = Principal <$> (unpackWhole >>= look) <*> unpackWhole


packLineage :: Ord permission => Lineage permission -> Numbering permission Packed
packLineage = \case
    Root signed controls -> joined [pure (packWhole 0), signing signed, controlling controls]
    Events parent signed controls -> joined [pure (packWhole 1), numbering parent, signing signed, controlling controls]
    Merge parents -> joined [pure (packWhole 2), ids parents]
    Resolution parents drops signed -> joined [pure (packWhole 3), ids parents, ids drops, signing signed]
    where
        joined = fmap mconcat . sequenceA
        ids = many' numbering . Set.toAscList
        signing signed =
            joined
                [ principal (author signed)
                , many' principal (Set.toAscList (cosigners signed))
                , many'
                    (\(p, needed) -> (<>) <$> principal p <*> permissions needed)
                    (Map.toAscList (relies signed))
                ]
        controlling = many' (\(at, c) -> (packWhole at <>) <$> control c) . Map.toAscList
        control = \case
            Enrol e ->
                joined
                    [ pure (packWhole 0)
                    , permissions (grants e)
                    , optional principal (succeeds e)
                    , pure (packWhole (fromEnum (proof e)))
                    ]
            EnrolForOneUse granted -> (packWhole 1 <>) <$> permissions granted
            Revoke p -> joined [pure (packWhole 2), principal p]
            Withdraw p taken -> joined [pure (packWhole 3), principal p, permissions taken]
            Entrust key to ->
                joined [pure (packWhole 4 <> packBytes (keyNameBytes key)), many' recipient (Set.toAscList to)]
        recipient = \case
            Enrolled p -> joined [pure (packWhole 0), principal p]
            EnrolledHere n -> pure (packWhole 1 <> packWhole n)
        optional one = fmap (packMaybe id) . traverse one


unpackLineage :: Look CommitId -> Look (Set permission) -> Unpacking (Lineage permission)
unpackLineage look numberedGrant =
    unpackWhole >>= \case
        0 -> Root <$> signing <*> controlling
        1 -> Events <$> (unpackWhole >>= look) <*> signing <*> controlling
        2 -> Merge <$> ids
        3 -> Resolution <$> ids <*> ids <*> signing
        _ -> unfit
    where
        ids = Set.fromDistinctAscList <$> unpackMany (unpackWhole >>= look)
        who = unpackPrincipal look
        granted = unpackWhole >>= numberedGrant
        signing =
            Signed
                <$> who
                <*> (Set.fromDistinctAscList <$> unpackMany who)
                <*> (Map.fromDistinctAscList <$> unpackMany ((,) <$> who <*> granted))
        controlling = Map.fromDistinctAscList <$> unpackMany ((,) <$> unpackWhole <*> control)
        control =
            unpackWhole >>= \case
                0 -> Enrol <$!> (Enrolment <$> granted <*> unpackMaybe who <*> proof')
                1 -> EnrolForOneUse <$> granted
                2 -> Revoke <$> who
                3 -> Withdraw <$> who <*> granted
                4 ->
                    Entrust
                        <$> (unpackBytes >>= orUnfit . keyName)
                        <*> (Set.fromDistinctAscList <$> unpackMany recipient)
                _ -> unfit
        proof' =
            unpackWhole >>= \case
                0 -> pure NoProof
                1 -> pure ItsSignature
                2 -> pure ItsSignatureThroughout
                _ -> unfit
        recipient =
            unpackWhole >>= \case
                0 -> Enrolled <$> who
                1 -> EnrolledHere <$> unpackWhole
                _ -> unfit


-- | 一つずつ、要るときに読む。まだ読んでいないものは、もとのバイト列を指す。
data Bodies = Bodies {
    speakers :: !(IntMap Principal)
    , contentOf :: !(Map CommitId ByteString)
    }


-- | 並べ終えた、一つのコミットの中身。
data Composed = Composed !Principal !ByteString


-- | 一つずつ並べれば、読んだ本文をすぐに手放せる。
packEntry :: FastCodec permission event -> Entry event -> Composed
packEntry codec e =
    Composed
        (spokenBy e)
        ( built
            ( packMany (packBytes . built . packEvent codec) (spoken e)
                <> packDocument (packWhole . valueNumber) (about e)
                <> packDocument (packWhole . valueNumber) (because e)
            )
        )


built :: Packed -> ByteString
built = LBS.toStrict . Builder.toLazyByteString


packBodies :: FastCodec permission event -> Map CommitId Composed -> ByteString
packBodies codec entries = stamped codec (withTable ((<>) <$> many' principal voices <*> many' one (Map.toAscList entries)))
    where
        voices = Set.toAscList (Set.fromList [who | Composed who _ <- Map.elems entries])
        numbers = Map.fromList (zip voices [0 ..])
        one (i, Composed who content) =
            (<> packBytes (built (packWhole (Map.findWithDefault 0 who numbers) <> Builder.byteString content)))
                <$> numbering i


unpackBodies :: FastCodec permission event -> ByteString -> Maybe Bodies
unpackBodies codec = unstamped codec do
    look <- unpackTable
    voices <- unpackMany (unpackPrincipal look)
    Bodies (IntMap.fromDistinctAscList (zip [0 ..] voices)) . Map.fromList
        <$> unpackMany ((,) <$> (unpackWhole >>= look) <*> unpackSlice)


unpackEntry :: FastCodec permission event -> Bodies -> CommitId -> Maybe (Entry event)
unpackEntry codec bodies i =
    Map.lookup i (contentOf bodies) >>= unpacked do
        who <- unpackWhole >>= orUnfit . (`IntMap.lookup` speakers bodies)
        said' <- unpackMany (unpackSlice >>= orUnfit . unpackEvent codec)
        -- 付随情報と理由の中の値は、必ず自分のものを指す
        let
            own = unpackDocument (ValueRef i <$!> unpackWhole)
        Entry who said' <$> own <*> own


-- | コミットごとの、値の番号と中身。値のないコミットは入れない。
packValues :: Map CommitId (IntMap Plain) -> ByteString
packValues values =
    built (packText layout <> withTable (many' one (Map.toAscList values)))
    where
        one (i, held) = (<> packBytes (built (packMany value (IntMap.toAscList held)))) <$> numbering i
        value (n, plain) = packWhole n <> packDocument absurd plain


unpackValues :: ByteString -> Maybe (Map CommitId (IntMap Plain))
unpackValues = unpacked do
    ours <- unpackText
    orUnfit (guard (ours == layout))
    look <- unpackTable
    Map.fromList
        <$> unpackMany ((,) <$> (unpackWhole >>= look) <*> (unpackSlice >>= orUnfit . unpacked values))
    where
        values = IntMap.fromDistinctAscList <$> unpackMany ((,) <$> unpackWhole <*> unpackDocument unfit)
