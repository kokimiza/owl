{- | 開いた記録から、画面と問い合わせが読む形の、帳簿の状態と履歴を作る（packages/eyrie/docs/design/08-owl.md 8.11）。

規則が使う状態には、文の代わりに目印があり、端末と利用者は名簿の側にある。ここで、文を戻し、端末と利用者を入れる。できた状態は
規則の入力にしない。
-}
module Infrastructure.Lineage.Chronicle
    ( Chronicle (..)
    , chronicleOf
    , followed
    , reasonGiven
    )
where

import Data.ByteString (ByteString)
import Data.Foldable (fold)
import Data.Map.Strict (Map)
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.Word (Word32)
import Eyrie hiding (Judged)

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Eyrie qualified (Judged (..))

import Domain.Authority (Change (HandingKey), Permission (DeviceOf))
import Domain.Authority.Carried (Carried (..))
import Domain.Authority.Key (recordKeyNameBytes)
import Domain.Authority.Speaker (claimOf)
import Domain.Book
    ( BookId
    , BookState
    , TxHeader (..)
    , TxLink (..)
    , applyEvent
    , bookRedactions
    , noteTransaction
    )
import Domain.Book.Merge (mergeRule)
import Domain.Book.Step (Judged (..))
import Domain.Book.Transaction (txParents)
import Domain.Event (DomainEvent (..))
import Domain.Membership (MembershipEvent (..), PeerId)
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Digest (TxDigest, sha256)
import Domain.Shared.Id (Id (..), Kind (..))
import Infrastructure.Codec.Remark
import Infrastructure.Lineage.Application (Objection, txOf)
import Infrastructure.Lineage.Spoken
import Infrastructure.Lineage.Unveil

import Domain.Redaction qualified as Redaction


-- | 読む側の帳簿。
data Chronicle = Chronicle {
    chronicled :: BookState
    , transcript :: [(TxHeader, [DomainEvent])]
    -- ^ 採用された記録。親が子より先に並ぶ。解決で外したものも含む
    , writtenBy :: Map (Id 'KTx) PeerId
    -- ^ 記録した端末。復旧の鍵で書いた記録と、統合にはない
    , commitIds :: Map (Id 'KTx) CommitId
    -- ^ 抹消値の参照を Tx の値番号から Eyrie の commit に結び付ける
    , txDigests :: Map (Id 'KTx) TxDigest
    -- ^ 記録の識別子から作る Tx のダイジェスト。親の照合に使う
    , beyond :: [Id 'KTx]
    -- ^ 合わないので入れていない、ほかの系列の先端。なければ、採用された記録のすべてが入っている
    , readUpTo :: Set CommitId
    -- ^ どの先端まで読んだか
    , readWithout :: Set ValueRef
    , keyVersions :: Map Word32 ByteString
    , handedKeys :: Set ByteString
    -- ^ これまでに渡された記録の鍵の名前。再配布を新しい鍵と取り違えない

    {- \^ 鍵の版ごとの記録の鍵の名前。原本を封じる鍵は、その版の記録の鍵から導く
    ^ 読んだときの、抹消の宣言
    -}
    }
    deriving stock (Eq, Show)


-- | 一つの記録から取り出したもの。
data Told = Told {
    toldHeader :: TxHeader
    , toldEvents :: [DomainEvent]
    , toldBy :: Maybe PeerId
    , toldCommit :: CommitId
    , toldDigest :: TxDigest
    , toldKeys :: [ByteString]
    }


-- | 状態 @judged@ と、それを作った範囲の履歴から作る。
chronicleOf
    :: BookId
    -> Range s Grant
    -> Judged CommitId
    -> Record s Grant Spoken (Judged CommitId) Objection
    -> IO (Either Misread Chronicle)
chronicleOf book range judged r = fmap finished <$> toldIn book range r
    where
        included = Set.map refersTo (upTo range)
        finished (found, told) =
            let
                plainRecords = [(ordered (toldHeader one), toldEvents one) | one <- reverse told]
                -- eyrie は統合に親だけを記録する。照会の Tx には最初の親にない
                -- 祖先を、親から子へ一度ずつ並べて渡す（設計書 9.3）。
                links =
                    Map.fromList
                        [ (txId h, txParents (txLink h))
                        | one <- told
                        , let
                            h = toldHeader one
                        ]
                ordered h = case txLink h of
                    Merges parents _ ->
                        let
                            base = reachable [NE.head parents]
                            added = reachable (NE.tail parents) `Set.difference` base
                            order =
                                [ i
                                | one <- reverse told
                                , let
                                    i = txId (toldHeader one)
                                , Set.member i added
                                ]
                        in
                            h {txLink = Merges parents order}
                    _ -> h
                reachable = visit Set.empty
                visit seen [] = seen
                visit seen (i : rest)
                    | Set.member i seen = visit seen rest
                    | otherwise = visit (Set.insert i seen) (Map.findWithDefault [] i links <> rest)
                commitByTx = Map.fromList [(txId (toldHeader one), toldCommit one) | one <- told]
                declared =
                    Set.fromList
                        [ ValueRef commit (Redaction.redactedSlot value)
                        | (_, events) <- plainRecords
                        , RedactionEvent (Redaction.ValuesRedacted values _ _) <- events
                        , value <- NE.toList values
                        , Redaction.isValueRedacted
                            (Redaction.redactedTx value)
                            (Redaction.redactedSlot value)
                            (bookRedactions (judgedBook judged))
                        , Just commit <- [Map.lookup (Redaction.redactedTx value) commitByTx]
                        ]
                wording = wordingFrom (erasures r <> declared) (notArrived r) found
                records = [(header, unveil wording events) | (header, events) <- plainRecords]
            in
                Chronicle {
                    chronicled = foldl' noteTransaction (unveil wording (judgedBook judged)) records
                    , transcript = records
                    , writtenBy = Map.fromList [(txId (toldHeader one), peer) | one <- told, Just peer <- [toldBy one]]
                    , commitIds = Map.fromList [(txId (toldHeader one), toldCommit one) | one <- told]
                    , txDigests = Map.fromList [(txId (toldHeader one), toldDigest one) | one <- told]
                    , beyond = map txOf (Set.toList (Set.difference (adoptedHeads (calculated r)) included))
                    , readUpTo = included
                    , readWithout = erasures r
                    , keyVersions = snd (versionsOf (reverse told))
                    , handedKeys = fst (versionsOf (reverse told))
                    }


{- | この端末が書いた後の帳簿を、書く前に読んだものから作る。続けて一件書いただけなら、その一件だけを読む。

ほかの端末から受け取った後には使わない。記録が同じでも、届いていなかった値が届いていることがある。
-}
followed
    :: BookId
    -> Chronicle
    -> Record s Grant Spoken (Judged CommitId) Objection
    -> IO (Maybe (Either Misread Chronicle))
followed book earlier r
    | [top] <- Set.toList (position r)
    , null (beyond earlier)
    , [before'] <- Set.toList (readUpTo earlier)
    , Just from <- locate r before'
    , erasures r == readWithout earlier =
        fmap (one top before')
            <$> toldIn book ((wholeRange r) {upTo = Set.singleton top, notIn = Set.singleton from}) r
            >>= pure . either (Just . Left) (fmap Right)
    | otherwise = pure Nothing
    where
        one top before' (found, told) = case told of
            [single]
                | null [() | RedactionEvent Redaction.ValuesRedacted {} <- toldEvents single]
                , Follows parent <- txLink header
                , parent == txOf before' ->
                    Just
                        earlier {
                            chronicled = noteTransaction (foldl' applyEvent (chronicled earlier) events) (header, [])
                            , transcript = transcript earlier <> [(header, events)]
                            , writtenBy = maybe id (Map.insert (txId header)) (toldBy single) (writtenBy earlier)
                            , commitIds = Map.insert (txId header) (toldCommit single) (commitIds earlier)
                            , txDigests = Map.insert (txId header) (toldDigest single) (txDigests earlier)
                            , keyVersions =
                                foldl'
                                    ( assignVersion
                                        [name | name <- toldKeys single, Set.notMember name (handedKeys earlier)]
                                    )
                                    (keyVersions earlier)
                                    (versionsIn events)
                            , handedKeys = handedKeys earlier <> Set.fromList (toldKeys single)
                            , readUpTo = Set.singleton (refersTo top)
                            }
                where
                    header = toldHeader single
                    events = unveil (wordingFrom Set.empty Set.empty found) (toldEvents single)
            _ -> Nothing


-- | 範囲の中の、採用された記録と、その値。新しいものが先。
toldIn
    :: BookId
    -> Range s Grant
    -> Record s Grant Spoken (Judged CommitId) Objection
    -> IO (Either Misread (Map ValueRef Text, [Told]))
toldIn book range r = foldWithValues r range gather (Map.empty, [])
    where
        gather (found, told) entry values
            | isAdopted (Eyrie.judgedAs entry) =
                (keepValues (identity (Eyrie.judgedFootprint entry)) values found, tell book entry : told)
            | otherwise = (found, told)


tell :: BookId -> Eyrie.Judged Grant Spoken violation -> Told
tell book entry =
    Told
        (TxHeader book (txOf (identity print')) link actor at)
        events
        peer
        (identity print')
        (sha256 (commitIdBytes (identity print')))
        keys
    where
        print' = Eyrie.judgedFootprint entry
        remark = Eyrie.judgedEntry entry >>= either (const Nothing) Just . fromRemark . about
        (actor, at) = case remark of
            Just said' -> (User (claimOf (using said') (saidAs said')), saidAt said')
            -- 統合には、書いた者も時刻もない
            Nothing -> (System mergeRule, UTCTime (fromGregorian 1970 1 1) 0)
        events = [event | Stated event <- foldMap spoken (Eyrie.judgedEntry entry)]
        keys =
            [ recordKeyNameBytes name
            | Carrying (Carried (HandingKey name _) _) <- foldMap spoken (Eyrie.judgedEntry entry)
            ]
        -- 最初の記録を書いた端末は、その記録で登録される。使った権限には、まだない
        peer = listToMaybe (founders <> [d | DeviceOf d <- Set.toList held])
        founders = [d | MembershipEvent (OrganizationCreated _ _ d _ _) <- events]
        held = fold do
            who <- spokenBy <$> Eyrie.judgedEntry entry
            Map.lookup (whoIs who) . using =<< remark
        link = case lineage print' of
            Root _ _ -> Genesis
            Events parent _ _ -> Follows (txOf parent)
            Merge parents -> maybe Genesis (`Merges` []) (named parents)
            Resolution parents dropped _ ->
                maybe
                    Genesis
                    ( \from ->
                        Resolves
                            from
                            []
                            (map txOf (Set.toList dropped))
                            (foldMap (reasonGiven . because) (Eyrie.judgedEntry entry))
                    )
                    (named parents)
        named = NE.nonEmpty . map txOf . Set.toList


-- | 競合を解いた理由。
reasonGiven :: Document r -> Text
reasonGiven = \case
    Written text -> text
    _ -> ""


-- | 記録が決める鍵の版。組織の作成が 1、鍵の更新がその版。
versionsIn :: [DomainEvent] -> [Word32]
versionsIn events =
    [1 | MembershipEvent (OrganizationCreated {}) <- events]
        <> [version | MembershipEvent (DataKeyRotated version) <- events]


{- | 版ごとの記録の鍵の名前。版を決める記録で新しく渡した鍵が、その版の鍵である。
前に渡した鍵を同じ記録で渡し直しても、版の鍵にはならない。
-}
versionsOf :: [Told] -> (Set ByteString, Map Word32 ByteString)
versionsOf = foldl' step (Set.empty, Map.empty)
    where
        step (seen, versions) one =
            ( seen <> Set.fromList (toldKeys one)
            , foldl' (assignVersion fresh) versions (versionsIn (toldEvents one))
            )
            where
                fresh = [name | name <- toldKeys one, Set.notMember name seen]


assignVersion :: [ByteString] -> Map Word32 ByteString -> Word32 -> Map Word32 ByteString
assignVersion fresh versions version = case fresh of
    [name] -> Map.insert version name versions
    _ -> versions
