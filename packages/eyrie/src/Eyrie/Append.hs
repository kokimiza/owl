-- | 記録に、一つのコミットを加える（設計書 4.3、5.5）。
module Eyrie.Append
    ( append
    , endorse
    , mergeHeads
    , resolve
    , Choice (..)
    )
where

import Control.Monad (join, unless)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE)
import Data.Bifunctor (first)
import Data.Foldable (asum)
import Data.Map.Strict (Map)
import Data.Set (Set)

import Data.ByteString qualified as BS
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Application
import Eyrie.Appraise
import Eyrie.Commit
import Eyrie.Compose
import Eyrie.Digest
import Eyrie.Document hiding (Fields)
import Eyrie.Erase
import Eyrie.Format.Body
import Eyrie.Format.Fields (Reference)
import Eyrie.History (Defect (..))
import Eyrie.Judge.Judgement
import Eyrie.Name
import Eyrie.Record
import Eyrie.Settle
import Eyrie.Shelf
import Eyrie.Store

import Eyrie.Judge qualified as Judge


type Written s permission event state violation =
    Either (AppendFailure permission violation) (Done (Record s permission event state violation))


{- | 採用された先端の一つに、一つのコミットを加える。

署名には人の操作が要ることがあるので、排他を取る前に済ませる。根拠にした履歴が変わっていないことは、排他の中で確かめる。
成功を返したら、電源が落ちても残る（EI-5）。
-}
append
    :: (Eq violation, Ord permission)
    => Record s permission event state violation
    -> CommitRef s
    -> Principal
    -> Signer
    -> Draft
    -> IO (Written s permission event state violation)
append r parent who signer draft = runExceptT do
    sound r
    unless (Set.member parent (position r)) (throwE NotAHead)
    saying r (refersTo parent) who draft >>= \body -> adding r (SignedBy signer (Map.elems (besides draft))) body (alone r)


{- | 除外されたコミットの上に書き、それと祖先を受け入れる（裏書き、FR-EYR-116）。間違って裏書きしないよう、'append' とは
別の操作にする（FR-EYR-103）。
-}
endorse
    :: (Eq violation, Ord permission)
    => Record s permission event state violation
    -> CommitRef s
    -> Principal
    -> Signer
    -> Draft
    -> IO (Written s permission event state violation)
endorse r parent who signer draft = runExceptT do
    sound r
    case Judge.judgementOf (calculated r) (refersTo parent) of
        Just judgement | not (isAdopted judgement) -> pure ()
        _ -> throwE NotExcluded
    body <- saying r (refersTo parent) who draft
    adding r (SignedBy signer (Map.elems (besides draft))) body \added inHand -> do
        fetching <- reading r inHand
        appraised <- reappraise (application r) fetching (kept r) (calculated r) [added]
        pure case leftOut appraised of
            []
                | any isAdopted (Judge.judgementOf (Judge.evaluation (progress appraised)) (refersTo parent)) ->
                    Right (progress appraised)
                | otherwise -> Left NotRestorable
            -- 裏書きすると、もう無視できない
            left -> Left (maybe Impossible Unread (asum [Map.lookup (identity f) (kept r) >>= strange | f <- left]))


{- | 採用された先端のすべてを、一つに合わせる。どの端末が行っても、同じコミットになる（FR-EYR-046、119）。合わなければ、
何も書かない。主体は、鍵を選ぶためだけに使う。
-}
mergeHeads
    :: (Eq violation, Ord permission)
    => Record s permission event state violation
    -> Principal
    -> IO (Written s permission event state violation)
mergeHeads r who = runExceptT do
    sound r
    parents <- joined r
    adding r (UnsignedFrom who) (const (mergeOf (secret r) (label r) parents)) (alone r)


-- | 人が選んだ、競合の解き方。
data Choice s = Choice {
    drops :: Set (CommitRef s)
    , reason :: Document Plain
    , remark :: Document Plain
    -- ^ 付随情報
    , agreeing :: Map Principal Signer
    -- ^ 著者のほかに署名する主体（FR-EYR-142）
    }


-- | 合わない先端を、一部のコミットを外して合わせる（FR-EYR-053）。
resolve
    :: (Eq violation, Ord permission)
    => Record s permission event state violation
    -> Principal
    -> Signer
    -> Choice s
    -> IO (Written s permission event state violation)
resolve r who signer choice = runExceptT do
    sound r
    parents <- joined r
    by <- bylineOf r who (agreeing choice)
    dropped <- Map.fromList <$> traverse (referenceTo r . refersTo) (Set.toList (drops choice))
    adding
        r
        (SignedBy signer (Map.elems (agreeing choice)))
        ( \name ->
            Body
                (label r)
                name
                (forNew (digests (application r)))
                (ResolutionBody by parents dropped (remark choice) (reason choice))
        )
        (alone r)


sound :: Record s permission event state violation -> Writing permission violation ()
sound r = unless (null (troubles r)) (throwE Unsound)


referenceTo
    :: Record s permission event state violation -> CommitId -> Writing permission violation Reference
referenceTo r i = maybe (throwE (Unplaced UnknownSigner)) (pure . (i,) . named) (Map.lookup i (kept r))


bylineOf
    :: Record s permission event state violation
    -> Principal
    -> Map Principal signer
    -> Writing permission violation Byline
bylineOf r who others = do
    by <- referenceTo r (enrolledIn who)
    Byline (by, enrolledAt who)
        <$> Map.traverseWithKey (\p _ -> snd <$> referenceTo r (enrolledIn p)) others


-- | 採用された先端のすべて。二つ以上あるときだけ。
joined :: Record s permission event state violation -> Writing permission violation Several
joined r = do
    parents <- traverse (referenceTo r) (Set.toList (heads r))
    maybe (throwE NothingToJoin) pure (several (Map.fromList parents))


saying
    :: Record s permission event state violation
    -> CommitId
    -> Principal
    -> Draft
    -> Writing permission violation (Name -> Body Plain)
saying r parent who draft = do
    by <- bylineOf r who (Map.fromList [(p, signer) | (Enrolled p, signer) <- cosigning])
    from <- referenceTo r parent
    pure \name ->
        Body
            (label r)
            name
            (forNew (digests (application r)))
            (EventsBody by newcomers from (said draft) (aside draft))
    where
        -- 封の署名は、前からの主体、このコミットで登録した主体の順。'Enrollee' の順と同じ
        cosigning = Map.toList (besides draft)
        newcomers = IntSet.fromList [n | (EnrolledHere n, _) <- cosigning]


-- | 一つだけ加えた後の採否。
alone
    :: (Eq violation, Ord permission)
    => Record s permission event state violation
    -> Judging permission event state violation
alone r added inHand = do
    fetching <- reading r inHand
    Right <$> Judge.advance (ruling (application r)) fetching [added] (calculated r)


reading
    :: Record s permission event state violation
    -> Map CommitId (Entry event)
    -> ExceptT Misread IO (Fetching event)
reading r inHand = do
    shelf <- lift (shelfOf r)
    pure (entriesFrom (application r) shelf (Map.keysSet (files r)) (kept r) inHand)


adding
    :: Ord permission
    => Record s permission event state violation
    -> Signing
    -> (Name -> Body Plain)
    -> Judging permission event state violation
    -> Writing permission violation (Done (Record s permission event state violation))
adding r signing body judge = do
    ready <-
        composed (Setting (application r) (custody r) (secret r) (enrolled r)) signing body judge
    let
        path = CommitFile (named (readyKept ready))
    creation <-
        ExceptT . fmap (join . first NotStored) . exclusively (store r) $ \w -> runExceptT do
            (others, lost) <- stored (runExceptT (differences r))
            unless (Set.null others) (throwE HeadsMoved)
            unless (Set.null lost) (throwE (FilesLost lost))
            stored (createNew w path (envelope ready))
    settledBy creation
    lift (finishErasureSince r (extended path ready))
    where
        extended path ready =
            r {
                calculated = judged
                , kept = kept'
                , enrolled = Map.union (readyEnrolled ready) (enrolled r)
                , files = Map.insert path (BS.length (envelope ready)) (files r)
                , erasures =
                    -- ほかの採否が変わらなければ、自分の宣言を足すだけで済む
                    if Map.null (Judge.changes (readyProgress ready))
                        then Set.union (declares (readyKept ready)) (erasures r)
                        else declared judged kept'
                }
            where
                judged = Judge.evaluation (readyProgress ready)
                kept' =
                    Map.insert
                        (readyIdentity ready)
                        (readyKept ready) {copies = Map.singleton path (mconcat (Map.elems (copies (readyKept ready))))}
                        (kept r)


stored :: IO (Either StoreFailure a) -> Writing permission violation a
stored = ExceptT . fmap (first NotStored)


settledBy :: Creation -> Writing permission violation ()
settledBy = \case
    Created -> pure ()
    AlreadyThere -> throwE Impossible
    MayVanish failure -> throwE (Uncertain failure)
