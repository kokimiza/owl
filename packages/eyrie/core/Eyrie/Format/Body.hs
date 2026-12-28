-- | コミットの本文（設計書 2.3）。種類ごとに、持てる欄が違う。
module Eyrie.Format.Body
    ( Body (..)
    , Content (..)
    , Typed (..)
    , Several
    , several
    , severalToMap
    , mergeOf
    , Byline (..)
    , writer
    , signersIn
    , bodyDocument
    , readBody
    )
where

import Control.Monad (guard, unless)
import Control.Monad.Trans.Class (lift)
import Data.Either (isLeft, isRight, lefts, rights)
import Data.IntSet (IntSet)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Text (Text)

import Data.IntSet qualified as IntSet
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map

import Eyrie.Commit (CommitId, DigestName (..), Principal (..))
import Eyrie.Digest
import Eyrie.Document hiding (Fields)
import Eyrie.Failure
import Eyrie.Format.Fields
import Eyrie.Name


-- | 型の名前と版を付けた、イベントの中身（FR-EYR-019）。
data Typed r = Typed {
    typeName :: Text
    , typeVersion :: Int53
    , typedValue :: Document r
    }
    deriving stock (Eq, Foldable, Functor, Show, Traversable)


-- | 二つ以上の親。ダイジェストの順に並び、重複がない。
newtype Several = Several (Map CommitId Name)
    deriving stock (Eq, Show)


several :: Map CommitId Name -> Maybe Several
several commits = Several commits <$ guard (Map.size commits >= 2)


severalToMap :: Several -> Map CommitId Name
severalToMap (Several commits) = commits


data Body r = Body {
    bodyRecord :: RecordName
    , bodyName :: Name
    , bodyMethod :: DigestName
    , bodyContent :: Content r
    }
    deriving stock (Eq, Foldable, Functor, Show, Traversable)


-- | 著者と、連名で署名する主体。連名は、登録の位置の順に並び、重複も、著者もない。
data Byline = Byline {
    writtenAs :: Signatory
    , jointly :: Map Principal Name
    -- ^ 登録したコミットの名前を添える
    }
    deriving stock (Eq, Show)


writer :: Byline -> Principal
writer = principalOf . writtenAs


principalOf :: Signatory -> Principal
principalOf ((enrolling, _), at) = Principal enrolling at


-- | 署名する主体。著者、連名の順。統合にはない。封の署名も、この順に並ぶ（設計書 2.2）。
signersIn :: CommitId -> Body r -> [Principal]
signersIn here body = case bodyContent body of
    RootBody _ self _ _ -> [Principal here self]
    EventsBody by newcomers _ _ _ -> signing by <> map (Principal here) (IntSet.toAscList newcomers)
    MergeBody _ -> []
    ResolutionBody by _ _ _ _ -> signing by
    where
        signing by = writer by : Map.keys (jointly by)


-- | 抹消できる値を持つ欄は、本文に現れる順に並べる。番号は、この順に付く（設計書 2.6）。
data Content r
    = -- | 著者は、自分の中の登録イベントの番号で指す
      RootBody RootSecret Int (NonEmpty (Typed r)) (Document r)
    | -- | 署名する主体、このコミットで登録して連名もする主体（イベントの番号）、一つの親、イベント、付随情報
      EventsBody Byline IntSet Reference (NonEmpty (Typed r)) (Document r)
    | MergeBody Several
    | -- | 署名する主体、親、外すコミット、付随情報、理由
      ResolutionBody Byline Several (Map CommitId Name) (Document r) (Document r)
    deriving stock (Eq, Foldable, Functor, Show, Traversable)


-- | 親だけから決まる、統合の本文。どの端末が作っても同じになる（FR-EYR-046）。
mergeOf :: RootSecret -> RecordName -> Several -> Body r
mergeOf secret inRecord parents =
    Body {
        bodyRecord = inRecord
        , bodyName = mergeName secret (Map.keys (severalToMap parents))
        , bodyMethod = sha256Commit
        , bodyContent = MergeBody parents
        }


-- | 統合の規則の版。名前の計算の仕方と、ダイジェストの方式を決める。
mergeRule :: Text
mergeRule = "eyrie/merge/1"


bodyDocument :: Body r -> Document r
bodyDocument (Body inRecord name (DigestName method) content) =
    object (common <> specific)
    where
        common =
            [ ("digest", Written method)
            , ("name", Written (toHex (nameBytes name)))
            , ("record", Written (toHex (recordNameBytes inRecord)))
            ]
        specific = case content of
            RootBody secret self events meta ->
                [ ("kind", Written "root")
                , ("author", object [("self", Small (Int53 (fromIntegral self)))])
                , ("events", eventList events)
                , ("meta", meta)
                , ("secret", Written (toHex (rootSecretBytes secret)))
                ]
            EventsBody by newcomers parent events meta ->
                [ ("kind", Written "events")
                , ("author", signatory (writtenAs by))
                ,
                    ( "cosigners"
                    , List
                        ( jointList by
                            <> [object [("self", Small (Int53 (fromIntegral n)))] | n <- IntSet.toAscList newcomers]
                        )
                    )
                , ("events", eventList events)
                , ("meta", meta)
                , ("parents", List [reference parent])
                ]
            MergeBody parents ->
                [ ("kind", Written "merge")
                , ("parents", references (severalToMap parents))
                , ("rule", Written mergeRule)
                ]
            ResolutionBody by parents drops meta reason ->
                [ ("kind", Written "resolution")
                , ("author", signatory (writtenAs by))
                ,
                    ( "cosigners"
                    , List (jointList by)
                    )
                , ("drops", references drops)
                , ("meta", meta)
                , ("parents", references (severalToMap parents))
                , ("reason", reason)
                ]
        jointList by = [signatory ((commit, held), at) | (Principal commit at, held) <- Map.toAscList (jointly by)]
        references = List . fmap reference . Map.toAscList
        eventList = List . fmap event . NonEmpty.toList
        event (Typed kind version value) =
            object [("type", Written kind), ("value", value), ("version", Small version)]


readBody :: Methods -> Document r -> Either Unreadable (Body r)
readBody methods = record do
    method <- field "digest" (fmap DigestName . aText)
    unless (Map.member method methods) (lift (Left (Newer (DigestMethod method))))
    name <- field "name" (bytesOf mkName)
    inRecord <- field "record" (bytesOf recordName)
    Body inRecord name method <$> (field "kind" aText >>= contentOf method)
    where
        contentOf method = \case
            "root" ->
                RootBody
                    <$> field "secret" (bytesOf rootSecret)
                    <*> field "author" (record (field "self" aCount))
                    <*> field "events" eventList
                    <*> field "meta" theDocument
            "events" -> do
                (by, newcomers) <- bylineWith
                EventsBody by newcomers
                    <$> field "parents" onlyOne
                    <*> field "events" eventList
                    <*> field "meta" theDocument
            "merge" -> do
                rule <- field "rule" aText
                unless (rule == mergeRule) (lift (Left (Newer (MergeRule rule))))
                unless (method == sha256Commit) (lift misshapen)
                MergeBody <$> field "parents" atLeastTwo
            "resolution" ->
                ResolutionBody
                    <$> byline
                    <*> field "parents" atLeastTwo
                    <*> field "drops" (ascending methods)
                    <*> field "meta" theDocument
                    <*> field "reason" theDocument
            _ -> lift misshapen
        -- 解決は、主体を登録できない
        byline = bylineWith >>= \(by, newcomers) -> by <$ unless (IntSet.null newcomers) (lift misshapen)
        bylineWith = do
            by <- field "author" (aSignatory methods)
            cosigning <- field "cosigners" (aList cosigner)
            let
                (earlier, later) = span isLeft cosigning
                others = lefts earlier
                newcomers = rights later
                ids = principalOf <$> others
            unless (all isRight later && and (zipWith (<) newcomers (drop 1 newcomers))) (lift misshapen)
            unless
                (and (zipWith (<) ids (drop 1 ids)) && principalOf by `notElem` ids)
                (lift misshapen)
            pure
                ( Byline by (Map.fromDistinctAscList [(principalOf other, snd (fst other)) | other <- others])
                , IntSet.fromDistinctAscList newcomers
                )
        cosigner value =
            either
                (const (Left <$> aSignatory methods value))
                (Right . Right)
                (record (field "self" aCount) value)
        onlyOne value =
            ascending methods value >>= \commits -> case Map.toList commits of
                [parent] -> Right parent
                _ -> misshapen
        atLeastTwo value = ascending methods value >>= maybe misshapen Right . several
        eventList value = aList (record event) value >>= maybe misshapen Right . NonEmpty.nonEmpty
        event = Typed <$> field "type" aText <*> field "version" aSmall <*> field "value" theDocument
