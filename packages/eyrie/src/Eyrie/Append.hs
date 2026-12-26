-- | 追記と、新しい記録（設計書 4.3）。
module Eyrie.Append
    ( append
    , createRecord
    , AppendFailure (..)
    )
where

import Control.Monad (join, unless, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT, throwE)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Foldable (asum, toList, traverse_)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Set (Set)

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Application
import Eyrie.Commit
import Eyrie.Digest
import Eyrie.Document hiding (Fields)
import Eyrie.Envelopes
import Eyrie.Erase
import Eyrie.Failure
import Eyrie.Format.Body
import Eyrie.Format.Commit
import Eyrie.Format.Fields (Reference)
import Eyrie.Format.Signature
import Eyrie.History (Defect (..))
import Eyrie.Interpret
import Eyrie.Judge.Judgement
import Eyrie.Name
import Eyrie.Record
import Eyrie.Store
import Eyrie.Survey (labelBytes)

import Eyrie.Judge qualified as Judge


data AppendFailure permission violation
    = -- | 開いた後に、ほかの書き手が進めた。開き直して、判断からやり直す
      HeadsMoved
    | -- | 採用された先端ではない
      NotAHead
    | -- | 使えないコミットがある（FR-EYR-101）
      Unsound
    | -- | 開いた後に、ファイルがなくなった
      FilesLost (Set Path)
    | -- | 規則が採用しない
      NotAdopted (Judgement permission violation)
    | -- | 履歴に置けない
      Unplaced Defect
    | -- | 書いたイベントを、利用側の関数が読めない
      Unread Unknown
    | Unwritten Unwritable
    | -- | 使ってよい鍵がない。新しい鍵を渡すコミットを、先に書く（FR-EYR-131）
      NoSafeKey
    | -- | 使ってよい鍵を、どれも持っていない
      KeysMissing (Set KeyName)
    | KeysUnread KeyFailure
    | NotSigned KeyFailure
    | -- | 登録した鍵の署名ではない
      WrongSigner Rejection
    | NotStored StoreFailure
    | {- | 書いたものは見えているが、電源断で消えるかもしれない。同じ内容をもう一度書くと二重になりうるので、開き直して
      確かめる
      -}
      Uncertain StoreFailure
    | -- | 新しい記録を作る場所に、すでに何かがある
      Occupied
    | CallbackRaised
    | -- | 起きないはずのこと。eyrie の不具合
      Impossible
    deriving stock (Eq, Show)


-- | 書く直前まで用意したもの。
data Ready permission event state violation = Ready {
    envelope :: ByteString
    , readyKept :: Kept event
    , readyIdentity :: CommitId
    , readyEnrolled :: Map Principal event
    , readyProgress :: Judge.Progress permission state violation
    }


type Writing permission violation = ExceptT (AppendFailure permission violation) IO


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
    -> IO (Either (AppendFailure permission violation) (Done (Record permission event state violation)))
append r parent who signer draft = runExceptT do
    unless (null (troubles r)) (throwE Unsound)
    unless (Set.member parent (position r)) (throwE NotAHead)
    by <- referenceTo (enrolledIn who)
    from <- referenceTo parent
    ready <-
        prepared
            (application r)
            (custody r)
            (label r)
            (secret r)
            (kept r)
            (enrolled r)
            signer
            (EventsBody (by, enrolledAt who) from)
            draft
            (\body reading' -> Right <$> Judge.advance (ruling (application r)) reading' [body] (calculated r))
    let
        path = CommitFile (named (readyKept ready))
    creation <-
        ExceptT . fmap (join . first NotStored) . exclusively (store r) $ \w -> runExceptT do
            unchanged
            stored (createNew w path (envelope ready))
    settledBy creation
    lift (finishErasure (extended path ready))
    where
        referenceTo :: CommitId -> Writing permission violation Reference
        referenceTo i = maybe (throwE (Unplaced UnknownAuthor)) (pure . (i,) . named) (Map.lookup i (kept r))

        unchanged = do
            present <- Set.unions <$> traverse (fmap found . stored . list (store r)) [Commits, Packs]
            let
                known = Map.keysSet (files r)
                lost = Set.difference known present
            unless (Set.isSubsetOf present known) (throwE HeadsMoved)
            unless (Set.null lost) (throwE (FilesLost lost))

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
                        (readyKept ready) {copies = Map.singleton path (heldIn ready)}
                        (kept r)
        heldIn = mconcat . Map.elems . copies . readyKept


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
    -> IO (Either (AppendFailure permission violation) (Done (Record permission event state violation)))
createRecord app keys at name self signer draft = runExceptT do
    rootKey <- lift (fresh 32 rootSecret)
    ready <-
        prepared app keys name rootKey Map.empty Map.empty signer (RootBody rootKey self) draft \body reading' ->
            fmap (fmap begun) (Judge.evaluate (ruling app) reading' body)
    let
        path = CommitFile (named (readyKept ready))
    (creation, labelled) <-
        ExceptT . fmap (join . first NotStored) . exclusively at $ \w -> runExceptT do
            present <- traverse (fmap found . stored . list at) [Top, Commits, Packs]
            unless (all Set.null present) (throwE Occupied)
            creation <- stored (createNew w path (envelope ready))
            (creation,) <$> lift (replace w Label (labelBytes name))
    settledBy creation
    pure
        ( Done
            Record {
                application = app
                , custody = keys
                , store = at
                , label = name
                , rootOf = readyIdentity ready
                , secret = rootKey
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


{- | 本文を作り、読み直し、採否を確かめ、鍵を選び、署名し、封をする。

採否と鍵は、このコミットを加えた履歴で決める。書いた後に開き直したときと、同じ計算になる（FR-EYR-048）。
-}
prepared
    :: Ord permission
    => Application permission event state violation
    -> Custody
    -> RecordName
    -> RootSecret
    -> Map CommitId (Kept event)
    -> Map Principal event
    -> Signer
    -> (NonEmpty (Typed (Salt, Plain)) -> Document (Salt, Plain) -> Content (Salt, Plain))
    -> Draft
    -> ( Footprint permission
         -> (CommitId -> Maybe (Entry event))
         -> Maybe (Either Defect (Judge.Progress permission state violation))
       )
    -> Writing permission violation (Ready permission event state violation)
prepared app keys inRecord rootKey known already signer body draft judge = do
    name <- lift (fresh 16 mkName)
    said' <- lift (traverse (traverse salted) (said draft))
    aside' <- lift (traverse salted (aside draft))
    unsigned <-
        except (first Unwritten (prepare methods (Body inRecord name sha256Commit (body said' aside'))))
    let
        here = preparedIdentity unsigned
        written = preparedBody unsigned
    understood <- raised (either (Left . Unread) Right (interpret app here written))
    let
        mine =
            Kept
                name
                Nothing
                (entry understood)
                (length written)
                (Map.singleton (CommitFile name) (valuesHeld written))
        enrolled' = Map.union (enrolments app understood) already
    progress <-
        raised case judge (footprint understood) (lookupEntry (Map.insert here mine known)) of
            Nothing -> Left Impossible
            Just (Left defect) -> Left (Unplaced defect)
            Just (Right progress) -> Right $! worked progress
    traverse_ (throwE . Unplaced) (Map.lookup here (Judge.refusedEntry progress))
    case judgementOf' here progress of
        Just Adopted -> pure ()
        Just judgement -> throwE (NotAdopted judgement)
        Nothing -> throwE Impossible
    author' <- maybe (throwE Impossible) (pure . author) (signedBy (lineage (footprint understood)))
    key <- keyFrom (Judge.safeKeys author' here (Judge.evaluation progress))
    signature <- ExceptT (first NotSigned <$> sign signer (messageOf (scheme signer) here))
    closed <-
        maybe (throwE Impossible) pure (close (Just (Signature (scheme signer) signature)) unsigned)
    let
        checking message = maybe (const Forged) (\e -> checkSignature app e message) (Map.lookup author' enrolled')
    checked <- raised (first WrongSigner (verify rootKey checking closed))
    nonce <- lift (fresh 24 mkNonce)
    bytes <- except (first Unwritten (sealCommit key nonce checked))
    pure (Ready bytes mine here (enrolments app understood) progress)
    where
        salted value = (,value) <$> fresh 32 mkSalt
        judgementOf' i progress = Judge.judgementOf (Judge.evaluation progress) i
        raised :: Either (AppendFailure permission violation) a -> Writing permission violation a
        raised = ExceptT . fmap (either (\CallbackFailed -> Left CallbackRaised) id) . guarding . pure
        keyFrom names = do
            when (Set.null names) (throwE NoSafeKey)
            held <- traverse (\name -> ExceptT (first KeysUnread <$> findKey keys name)) (toList names)
            maybe (throwE (KeysMissing names)) pure (asum held)
