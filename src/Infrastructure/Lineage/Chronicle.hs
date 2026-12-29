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

import Data.Foldable (fold)
import Data.Map.Strict (Map)
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Eyrie hiding (Judged)

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Eyrie qualified (Judged (..))

import Domain.Authority (Permission (DeviceOf))
import Domain.Authority.Speaker (claimOf)
import Domain.Book (BookId, BookState, TxHeader (..), TxLink (..), applyEvent, noteTransaction)
import Domain.Book.Merge (mergeRule)
import Domain.Book.Step (Judged (..))
import Domain.Event (DomainEvent (..))
import Domain.Membership (MembershipEvent (..), PeerId)
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Digest (TxDigest, sha256)
import Domain.Shared.Id (Id (..), Kind (..))
import Infrastructure.Codec.Remark
import Infrastructure.Lineage.Application (Objection, txOf)
import Infrastructure.Lineage.Spoken
import Infrastructure.Lineage.Unveil


-- | 読む側の帳簿。
data Chronicle = Chronicle {
    chronicled :: BookState
    , transcript :: [(TxHeader, [DomainEvent])]
    -- ^ 採用された記録。親が子より先に並ぶ。解決で外したものも含む
    , writtenBy :: Map (Id 'KTx) PeerId
    , txDigests :: Map (Id 'KTx) TxDigest
    {- ^ 記録の識別子から作る Tx のダイジェスト。親の照合に使う
    ^ 記録した端末。復旧の鍵で書いた記録と、統合にはない
    -}
    , beyond :: [Id 'KTx]
    -- ^ 合わないので入れていない、ほかの系列の先端。なければ、採用された記録のすべてが入っている
    , readUpTo :: Set CommitId
    -- ^ どの先端まで読んだか
    , readWithout :: Set ValueRef
    -- ^ 読んだときの、抹消の宣言
    }
    deriving stock (Eq, Show)


-- | 一つの記録から取り出したもの。
data Told = Told {
    toldHeader :: TxHeader
    , toldEvents :: [DomainEvent]
    , toldBy :: Maybe PeerId
    , toldDigest :: TxDigest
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
                wording = wordingFrom (erasures r) (notArrived r) found
                records = [(toldHeader one, unveil wording (toldEvents one)) | one <- reverse told]
            in
                Chronicle {
                    chronicled = foldl' noteTransaction (unveil wording (judgedBook judged)) records
                    , transcript = records
                    , writtenBy = Map.fromList [(txId (toldHeader one), peer) | one <- told, Just peer <- [toldBy one]]
                    , txDigests = Map.fromList [(txId (toldHeader one), toldDigest one) | one <- told]
                    , beyond = map txOf (Set.toList (Set.difference (adoptedHeads (calculated r)) included))
                    , readUpTo = included
                    , readWithout = erasures r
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
                | Follows parent <- txLink header
                , parent == txOf before' ->
                    Just
                        earlier {
                            chronicled = noteTransaction (foldl' applyEvent (chronicled earlier) events) (header, [])
                            , transcript = transcript earlier <> [(header, events)]
                            , writtenBy = maybe id (Map.insert (txId header)) (toldBy single) (writtenBy earlier)
                            , txDigests = Map.insert (txId header) (toldDigest single) (txDigests earlier)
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
        (sha256 (commitIdBytes (identity print')))
    where
        print' = Eyrie.judgedFootprint entry
        remark = Eyrie.judgedEntry entry >>= either (const Nothing) Just . fromRemark . about
        (actor, at) = case remark of
            Just said' -> (User (claimOf (using said') (saidAs said')), saidAt said')
            -- 統合には、書いた者も時刻もない
            Nothing -> (System mergeRule, UTCTime (fromGregorian 1970 1 1) 0)
        events = [event | Stated event <- foldMap spoken (Eyrie.judgedEntry entry)]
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
