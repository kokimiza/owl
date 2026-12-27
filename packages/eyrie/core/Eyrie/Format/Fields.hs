-- | 本文の欄の読み書き。知らない欄、足りない欄があれば読まない（FR-EYR-104）。
module Eyrie.Format.Fields
    ( Fields
    , record
    , field
    , object
    , aText
    , aSmall
    , aCount
    , aList
    , orNull
    , theDocument
    , bytesOf
    , misshapen
    , Reference
    , reference
    , aReference
    , ascending
    , Signatory
    , signatory
    , aSignatory
    , aCommitId
    , commitIdDocument
    , principalDocument
    , aPrincipal
    )
where

import Control.Monad (guard)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT (..), state)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import Data.Text (Text)

import Data.Map.Strict qualified as Map

import Eyrie.Commit (CommitId, DigestName (..), Principal (..), commitId, commitIdBytes, digestName)
import Eyrie.Digest
import Eyrie.Document
import Eyrie.Failure
import Eyrie.Name


-- | まだ読んでいない欄を持ち回る。
type Fields r = StateT (Map FieldName (Document r)) (Either Unreadable)


misshapen :: Either Unreadable a
misshapen = Left (Broken Misshapen)


-- | 欄をすべて読み切ったときだけ、値を返す。
record :: Fields r a -> Document r -> Either Unreadable a
record reading = \case
    Fields fields -> do
        (value, unread) <- runStateT reading fields
        if Map.null unread then Right value else misshapen
    _ -> misshapen


field :: Text -> (Document r -> Either Unreadable a) -> Fields r a
field name reading = do
    found <- state (Map.updateLookupWithKey (\_ _ -> Nothing) (FieldName name))
    lift (maybe misshapen reading found)


object :: [(Text, Document r)] -> Document r
object = Fields . Map.fromList . fmap (first FieldName)


aText :: Document r -> Either Unreadable Text
aText = \case
    Written text -> Right text
    _ -> misshapen


aSmall :: Document r -> Either Unreadable Int53
aSmall = \case
    Small n -> Right n
    _ -> misshapen


aCount :: Document r -> Either Unreadable Int
aCount value = do
    Int53 n <- aSmall value
    if n < 0 then misshapen else Right (fromIntegral n)


aList :: (Document r -> Either Unreadable a) -> Document r -> Either Unreadable [a]
aList item = \case
    List items -> traverse item items
    _ -> misshapen


orNull :: (Document r -> Either Unreadable a) -> Document r -> Either Unreadable (Maybe a)
orNull reading = \case
    Null -> Right Nothing
    value -> Just <$> reading value


theDocument :: Document r -> Either Unreadable (Document r)
theDocument = Right


bytesOf :: (ByteString -> Maybe a) -> Document r -> Either Unreadable a
bytesOf make value = aText value >>= maybe misshapen Right . (make =<<) . fromHex


-- | コミットを指す組。名前だけでは、同じ名前で中身の違うものを区別できない。
type Reference = (CommitId, Name)


commitIdDocument :: CommitId -> Document r
commitIdDocument commit = object [("alg", Written method), ("value", Written (toHex (commitIdBytes commit)))]
    where
        DigestName method = digestName commit


aCommitId :: Methods -> Document r -> Either Unreadable CommitId
aCommitId methods = record do
    written <- field "alg" (fmap DigestName . aText)
    -- 読んだ名前ではなく、方式の表の名前を使う。識別子ごとに、同じ名前を持たずに済む
    method <- case Map.lookupLE written methods of
        Just (known, _) | known == written -> pure known
        _ -> lift (Left (Newer (DigestMethod written)))
    field "value" (bytesOf (commitId method))


reference :: Reference -> Document r
reference (commit, name) = object [("digest", commitIdDocument commit), ("name", Written (toHex (nameBytes name)))]


aReference :: Methods -> Document r -> Either Unreadable Reference
aReference methods =
    record ((,) <$> field "digest" (aCommitId methods) <*> field "name" (bytesOf mkName))


-- | ダイジェストの順に並び、重複のない一覧。
ascending :: Methods -> Document r -> Either Unreadable (Map CommitId Name)
ascending methods value = do
    references <- aList (aReference methods) value
    let
        ids = fst <$> references
    maybe misshapen Right do
        guard (and (zipWith (<) ids (drop 1 ids)))
        pure (Map.fromDistinctAscList references)


-- | 署名した主体を、登録したイベントの位置で指す。
type Signatory = (Reference, Int)


signatory :: Signatory -> Document r
signatory (commit, event) = object [("commit", reference commit), ("event", Small (Int53 (fromIntegral event)))]


aSignatory :: Methods -> Document r -> Either Unreadable Signatory
aSignatory methods = record ((,) <$> field "commit" (aReference methods) <*> field "event" aCount)


-- | 名前を付けずに指す主体。端末の間の伝文と、手元の一覧で使う。
principalDocument :: Principal -> Document r
principalDocument (Principal enrolling event) =
    object [("commit", commitIdDocument enrolling), ("event", Small (Int53 (fromIntegral event)))]


aPrincipal :: Methods -> Document r -> Either Unreadable Principal
aPrincipal methods = record (Principal <$> field "commit" (aCommitId methods) <*> field "event" aCount)
