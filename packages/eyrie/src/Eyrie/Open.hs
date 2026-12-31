-- | 記録を開く（設計書 6.3）。
module Eyrie.Open
    ( openRecord
    , openRecordTo
    , openChoosing
    , SelectionFailure (..)
    , assembled
    , OpenFailure (..)
    )
where

import Control.Monad (unless, (<$!>))
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE, withExceptT)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import Data.Set (Set)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Application hiding (aside)
import Eyrie.Appraise
import Eyrie.Commit
import Eyrie.Copy
import Eyrie.Envelopes
import Eyrie.Erase
import Eyrie.Format.Discards
import Eyrie.Pack
import Eyrie.Record
import Eyrie.Shelf
import Eyrie.Sketch
import Eyrie.Store
import Eyrie.Survey
import Eyrie.Sweep
import Eyrie.Vouch

import Eyrie.Judge qualified as Judge


openRecord
    :: (Eq violation, Ord permission)
    => Application permission event state violation
    -> Custody
    -> Store
    -> IO (Either OpenFailure (Done (Record s permission event state violation)))
openRecord = openRecordTo Compared


-- | 確かめる深さを選んで開く（FR-EYR-063）。端末の鍵か 'copying' がなければ、どれを選んでも 'Whole' になる。
openRecordTo
    :: (Eq violation, Ord permission)
    => Depth
    -> Application permission event state violation
    -> Custody
    -> Store
    -> IO (Either OpenFailure (Done (Record s permission event state violation)))
openRecordTo depth app keys at =
    either (Left . failed) Right <$> openChoosing depth app keys at (const (pure (Right Map.empty)))
    where
        failed (SelectionOpenFailed _ failure) = failure
        failed _ = CallbackThrew


data SelectionFailure err
    = SelectionOpenFailed [Warning] OpenFailure
    | SelectionReadFailed [Warning] err
    | OutsideCandidates [Warning] (Map Principal CommitId)
    | AlreadySelected
    deriving stock (Eq, Show)


-- | 一度だけ読み取った記録を、選択を反映して再評価する。保守は最終結果に対してだけ行う。
openChoosing
    :: (Eq violation, Ord permission)
    => Depth
    -> Application permission event state violation
    -> Custody
    -> Store
    -> (Map Principal (Set CommitId) -> IO (Either err (Map Principal CommitId)))
    -> IO (Either (SelectionFailure err) (Done (Record s permission event state violation)))
openChoosing depth app keys at choose = runExceptT do
    ring <- lift (keyRing app keys)
    onDevice <- if depth == Whole then pure (Right Nothing) else lift (findDeviceKey keys)
    read' <-
        withExceptT (SelectionOpenFailed []) (survey app ring at depth (either (const Nothing) id onDevice))
    let
        notices = [CopiesUnused failure | Left failure <- [onDevice]]
        assembleWith warnings' definition =
            withExceptT
                (SelectionOpenFailed warnings')
                (ExceptT (assembled definition keys at depth read' Map.empty))
    Done initial firstWarnings <- assembleWith notices app
    let
        before = notices <> firstWarnings
        candidates = Judge.contested (calculated initial)
    choices <- withExceptT (SelectionReadFailed before) (ExceptT (choose candidates))
    let
        outside =
            Map.filterWithKey (\who id' -> maybe True (Set.notMember id') (Map.lookup who candidates)) choices
    unless (Map.null outside) (throwE (OutsideCandidates before outside))
    Done selected more <-
        if Map.null choices
            then pure (Done initial [])
            else assembleWith before app {ruling = (ruling app) {Judge.chosen = choices}}
    Done opened warned <- lift (finish read' selected)
    pure (Done opened (before <> more <> warned))


-- | 途中で止まった作業の続き。できなくても、開いた結果は返す。
finish
    :: Survey permission event
    -> Record s permission event state violation
    -> IO (Done (Record s permission event state violation))
finish read' opened = do
    settling <-
        if interrupted read'
            then either (pure . LeftUnsettled) (const []) <$> exclusively (store opened) (const (pure ()))
            else pure []
    relabelling <- if labelled read' then pure [] else writeLabel
    Done swept sweeping <- sweep opened leftovers
    Done tidied packing <- tidy swept
    Done erased erasing <- finishErasure tidied
    pure
        ( Done
            erased
            ( settling
                <> relabelling
                <> [DiscardsUnread | null (letGo read')]
                <> sweeping
                <> packing
                <> erasing
                <> [Strays names | names@(_ : _) <- [otherFiles read']]
            )
        )
    where
        -- 一覧にあるのに使えなかったのは、捨てる途中で止まり、親を先に失ったもの
        leftovers =
            Map.fromListWith
                Set.union
                [ (path, Set.singleton i)
                | (i, g) <- Map.toList (Map.withoutKeys (commits read') (Map.keysSet (everyKept opened)))
                , Map.member i (listed (discards opened))
                , path <- Map.keys (copies (keeping g))
                ]
        writeLabel = do
            wrote <- exclusively (store opened) \w -> replace w Label (labelBytes (label opened))
            pure (either (pure . LabelUnwritten) (const []) (either Left id wrote))


-- | 読んだものから、記録の値を作る。利用側の関数の例外は、失敗にする。
assembled
    :: (Eq violation, Ord permission)
    => Application permission event state violation
    -> Custody
    -> Store
    -> Depth
    -> Survey permission event
    -> Map CommitId (Entry event)
    -- ^ まだファイルに置いていないもの
    -> IO (Either OpenFailure (Done (Record s permission event state violation)))
assembled app keys at depth read' inHand =
    either (\CallbackFailed -> Left CallbackThrew) id <$> guarding do
        made <- runExceptT (assemble app keys at depth read' inHand)
        pure $! (\(Done r warned) -> finished r `seq` Done r warned) <$!> made


assemble
    :: (Eq violation, Ord permission)
    => Application permission event state violation
    -> Custody
    -> Store
    -> Depth
    -> Survey permission event
    -> Map CommitId (Entry event)
    -> Opening (Done (Record s permission event state violation))
assemble app keys at depth read' inHand = do
    (rootId, rootKey) <- case nonEmpty roots of
        Nothing -> throwE (RootMissing (closed read'))
        Just (one :| []) -> pure one
        Just several' -> throwE (SeveralRoots (foldMap (Set.singleton . fst) several'))
    let
        checked = vouch app rootKey nothingTrusted (commits read')
        known = vouched checked
    (firstOne, rest) <- case reverse (footprints checked) of
        f : fs | identity f == rootId -> pure (f, fs)
        _ -> throwE (RootMissing (refused checked))
    -- 採否を計算する前に写す。計算は、いま書いた写しから本文を読めばよく、もう一度復号しなくて済む
    (written, unwritten) <- lift case copyist read' of
        Nothing -> pure (Map.empty, Nothing)
        Just c -> do
            ring <- keyRing app keys
            writeCopies app c ring (wanting checked)
    let
        onDevice = deskKey <$> copyist read'
        copied' = Map.union written (fromCopies read')
    shelf <- lift (newShelf app keys at (surveyed read') (Desk onDevice copied'))
    let
        fetching = entriesFrom app shelf (Map.keysSet (sizes read')) known inHand
    appraised <-
        withExceptT Unreread (appraise app fetching known firstOne rest)
            >>= either (throwE . RootRefused) pure
    let
        judged = Judge.evaluation (progress appraised)
        out = Set.fromList (identity <$> leftOut appraised)
        settled = Map.withoutKeys known out
    -- 捨てられなくても、次に開いたときに捨てる
    bad <- lift (badCopies shelf)
    let
        -- まとめたファイルの写しは、作り直しても同じ名前になる
        old = Set.difference (idleCopies read') (foldMap filesOfCopy written)
    undiscarded <- lift (discardCopies at (Set.union old (foldMap filesOfCopy bad)))
    pure . (`Done` [CopiesUnwritten failure | Just failure <- [unwritten, undiscarded]]) $
        Record {
            application = app
            , custody = keys
            , store = at
            , label = surveyed read'
            , rootOf = rootId
            , secret = rootKey
            , calculated = judged
            , kept = settled
            , enrolled = registered checked
            , files = sizes read'
            , unusable =
                closed read'
                    <> filter (not . isLeftover) (refused checked)
                    <> [Misplaced i defect | (i, defect) <- Map.toList (Judge.refusedEntry (progress appraised))]
            , unread = [(f, k) | f <- leftOut appraised, Just k <- [Map.lookup (identity f) known]]
            , waiting = stillNeeding (`Map.member` known) <$> undecided read'
            , erasures = declared judged settled
            , discards = remembered
            , openedAt = maybe Whole (const depth) (copyist read')
            , desk = Desk onDevice (Map.filter (`Set.notMember` bad) copied')
            }
    where
        -- 一つでも確かめられないものがあるファイルは、写さない
        wanting checked =
            Map.mapMaybeWithKey
                (\path cover' -> Wanting cover' <$> (Map.lookup path inFiles >>= traverse (sure checked)))
                (Map.withoutKeys (uncopied read') (Set.fromList (foldMap troubled (closed read'))))
        inFiles =
            Map.fromListWith
                Map.union
                [ (path, Map.singleton i s {keeping = (keeping s) {copies = Map.singleton path held}})
                | (i, s) <- Map.toList (commits read')
                , (path, held) <- Map.toList (Map.intersection (copies (keeping s)) (uncopied read'))
                ]
        sure checked s
            | strange (keeping s) == Nothing
            , Just f <- outlined s
            , Map.member (identity f) (vouched checked) =
                Just s
            | otherwise = Nothing
        troubled = \case
            Unreadable path _ -> [path]
            NoKey path _ -> [path]
            _ -> []
        remembered = fromMaybe noDiscards (letGo read')
        isLeftover = \case
            Orphaned i _ -> Map.member i (listed remembered)
            _ -> False
        roots =
            [(i, rootKey) | (i, Sketch {rootly = Just rootKey}) <- Map.toList (commits read')]
