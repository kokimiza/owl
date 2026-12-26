-- | 記録に、一つのコミットを加える（設計書 4.3、5.5）。
module Eyrie.Append
    ( append
    , endorse
    , mergeHeads
    , resolve
    , createRecord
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
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Application
import Eyrie.Appraise
import Eyrie.Commit
import Eyrie.Compose
import Eyrie.Digest
import Eyrie.Document hiding (Fields)
import Eyrie.Envelopes
import Eyrie.Erase
import Eyrie.Format.Body
import Eyrie.Format.Fields (Reference)
import Eyrie.History (Defect (..))
import Eyrie.Judge.Judgement
import Eyrie.Name
import Eyrie.Record
import Eyrie.Settle
import Eyrie.Store
import Eyrie.Survey (labelBytes)

import Eyrie.Judge qualified as Judge


type Written permission event state violation =
    Either (AppendFailure permission violation) (Done (Record permission event state violation))


{- | 採用された先端の一つに、一つのコミットを加える。

署名には人の操作が要ることがあるので、排他を取る前に済ませる。根拠にした履歴が変わっていないことは、排他の中で確かめる。
成功を返したら、電源が落ちても残る（EI-5）。
-}
append
    :: (Eq violation, Ord permission)
    => Record permission event state violation
    -> CommitId
    -> Principal
    -> Signer
    -> Draft
    -> IO (Written permission event state violation)
append r parent who signer draft = runExceptT do
    sound r
    unless (Set.member parent (position r)) (throwE NotAHead)
    saying r parent who draft >>= \body -> adding r (SignedBy signer) body (alone r)


{- | 除外されたコミットの上に書き、それと祖先を受け入れる（裏書き、FR-EYR-116）。間違って裏書きしないよう、'append' とは
別の操作にする（FR-EYR-103）。
-}
endorse
    :: (Eq violation, Ord permission)
    => Record permission event state violation
    -> CommitId
    -> Principal
    -> Signer
    -> Draft
    -> IO (Written permission event state violation)
endorse r parent who signer draft = runExceptT do
    sound r
    case Judge.judgementOf (calculated r) parent of
        Just judgement | not (isAdopted judgement) -> pure ()
        _ -> throwE NotExcluded
    body <- saying r parent who draft
    adding r (SignedBy signer) body \added known' ->
        case reappraise (application r) known' (calculated r) [added] of
            Nothing -> Left Impossible
            Just appraised -> case leftOut appraised of
                [] -> Right (progress appraised)
                -- 裏書きすると、もう無視できない
                left -> Left (maybe Impossible Unread (asum [Map.lookup (identity f) known' >>= strange | f <- left]))


{- | 採用された先端のすべてを、一つに合わせる。どの端末が行っても、同じコミットになる（FR-EYR-046、119）。合わなければ、
何も書かない。主体は、鍵を選ぶためだけに使う。
-}
mergeHeads
    :: (Eq violation, Ord permission)
    => Record permission event state violation
    -> Principal
    -> IO (Written permission event state violation)
mergeHeads r who = runExceptT do
    sound r
    parents <- joined r
    adding r (UnsignedFrom who) (const (mergeOf (secret r) (label r) parents)) (alone r)


-- | 人が選んだ、競合の解き方。
data Choice = Choice {
    drops :: Set CommitId
    , reason :: Document Plain
    , remark :: Document Plain
    -- ^ 付随情報
    }


-- | 合わない先端を、一部のコミットを外して合わせる（FR-EYR-053）。
resolve
    :: (Eq violation, Ord permission)
    => Record permission event state violation
    -> Principal
    -> Signer
    -> Choice
    -> IO (Written permission event state violation)
resolve r who signer choice = runExceptT do
    sound r
    parents <- joined r
    (by, at) <- (,enrolledAt who) <$> referenceTo r (enrolledIn who)
    dropped <- Map.fromList <$> traverse (referenceTo r) (Set.toList (drops choice))
    adding
        r
        (SignedBy signer)
        ( \name ->
            Body
                (label r)
                name
                sha256Commit
                (ResolutionBody (by, at) parents dropped (remark choice) (reason choice))
        )
        (alone r)


sound :: Record permission event state violation -> Writing permission violation ()
sound r = unless (null (troubles r)) (throwE Unsound)


referenceTo
    :: Record permission event state violation -> CommitId -> Writing permission violation Reference
referenceTo r i = maybe (throwE (Unplaced UnknownAuthor)) (pure . (i,) . named) (Map.lookup i (kept r))


-- | 採用された先端のすべて。二つ以上あるときだけ。
joined :: Record permission event state violation -> Writing permission violation Several
joined r = do
    parents <- traverse (referenceTo r) (Set.toList (position r))
    maybe (throwE NothingToJoin) pure (several (Map.fromList parents))


saying
    :: Record permission event state violation
    -> CommitId
    -> Principal
    -> Draft
    -> Writing permission violation (Name -> Body Plain)
saying r parent who draft = do
    by <- referenceTo r (enrolledIn who)
    from <- referenceTo r parent
    pure \name ->
        Body (label r) name sha256Commit (EventsBody (by, enrolledAt who) from (said draft) (aside draft))


-- | 一つだけ加えた後の採否。
alone
    :: (Eq violation, Ord permission)
    => Record permission event state violation
    -> Footprint permission
    -> Map CommitId (Kept event)
    -> Either (AppendFailure permission violation) (Judge.Progress permission state violation)
alone r added known' =
    maybe
        (Left Impossible)
        Right
        (Judge.advance (ruling (application r)) (lookupEntry known') [added] (calculated r))


adding
    :: Ord permission
    => Record permission event state violation
    -> Signing
    -> (Name -> Body Plain)
    -> ( Footprint permission
         -> Map CommitId (Kept event)
         -> Either (AppendFailure permission violation) (Judge.Progress permission state violation)
       )
    -> Writing permission violation (Done (Record permission event state violation))
adding r signing body judge = do
    ready <-
        composed (Setting (application r) (custody r) (secret r) (kept r) (enrolled r)) signing body judge
    let
        path = CommitFile (named (readyKept ready))
    creation <-
        ExceptT . fmap (join . first NotStored) . exclusively (store r) $ \w -> runExceptT do
            (others, lost) <- stored (runExceptT (differences r))
            unless (Set.null others) (throwE HeadsMoved)
            unless (Set.null lost) (throwE (FilesLost lost))
            stored (createNew w path (envelope ready))
    settledBy creation
    lift (finishErasure (extended path ready))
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
                        then Set.union (foldMap (declaredBy (application r)) (told (readyKept ready))) (erasures r)
                        else declared (application r) judged kept'
                }
            where
                judged = Judge.evaluation (readyProgress ready)
                kept' =
                    Map.insert
                        (readyIdentity ready)
                        (readyKept ready) {copies = Map.singleton path (mconcat (Map.elems (copies (readyKept ready))))}
                        (kept r)


{- | 新しい記録を、空の場所に作る。根の著者は、根の中のイベントの番号で指す。記録の鍵も、根の中で著者に渡しておく
（書くのに使ってよい鍵の決まりは、根にも同じように当てはまる）。
-}
createRecord
    :: (Eq violation, Ord permission)
    => Application permission event state violation
    -> Custody
    -> Store
    -> RecordName
    -> Int
    -> Signer
    -> Draft
    -> IO (Written permission event state violation)
createRecord given from at inRecord self signer draft = runExceptT do
    rootKey' <- lift (fresh 32 rootSecret)
    ready <-
        composed
            (Setting given from rootKey' Map.empty Map.empty)
            (SignedBy signer)
            (\name -> Body inRecord name sha256Commit (RootBody rootKey' self (said draft) (aside draft)))
            ( \body known' ->
                maybe
                    (Left Impossible)
                    (either (Left . Unplaced) (Right . begun))
                    (Judge.evaluate (ruling given) (lookupEntry known') body)
            )
    let
        path = CommitFile (named (readyKept ready))
    (creation, labelled) <-
        ExceptT . fmap (join . first NotStored) . exclusively at $ \w -> runExceptT do
            present <- traverse (fmap found . stored . list at) [Top, Commits, Packs]
            unless (all Set.null present) (throwE Occupied)
            creation <- stored (createNew w path (envelope ready))
            (creation,) <$> lift (replace w Label (labelBytes inRecord))
    settledBy creation
    pure
        ( Done
            Record {
                application = given
                , custody = from
                , store = at
                , label = inRecord
                , rootOf = readyIdentity ready
                , secret = rootKey'
                , calculated = Judge.evaluation (readyProgress ready)
                , kept =
                    Map.singleton
                        (readyIdentity ready)
                        (readyKept ready) {copies = Map.mapKeys (const path) (copies (readyKept ready))}
                , enrolled = readyEnrolled ready
                , files = Map.singleton path (BS.length (envelope ready))
                , unusable = []
                , unread = []
                , waiting = Map.empty
                , erasures = Set.empty
                }
            (either (pure . LabelUnwritten) (const []) labelled)
        )
    where
        begun judged = Judge.Progress judged Map.empty Map.empty


stored :: IO (Either StoreFailure a) -> Writing permission violation a
stored = ExceptT . fmap (first NotStored)


settledBy :: Creation -> Writing permission violation ()
settledBy = \case
    Created -> pure ()
    AlreadyThere -> throwE Impossible
    MayVanish failure -> throwE (Uncertain failure)
