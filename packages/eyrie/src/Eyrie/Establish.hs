-- | 空の場所に、記録を置く。新しく作るか、ほかの端末から受け取り始める（設計書 4.3、5.7）。
module Eyrie.Establish
    ( createRecord
    , adoptRecord
    , AdoptFailure (..)
    )
where

import Control.Monad (unless)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE, withExceptT)
import Data.ByteString (ByteString)
import Data.Foldable (asum)

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Application
import Eyrie.Commit
import Eyrie.Compose
import Eyrie.Digest
import Eyrie.Envelopes
import Eyrie.Format.Body
import Eyrie.Format.Commit
import Eyrie.Format.Discards
import Eyrie.History (Defect (..))
import Eyrie.Import
import Eyrie.Interpret
import Eyrie.Name
import Eyrie.Open
import Eyrie.Record
import Eyrie.Shelf
import Eyrie.Sketch
import Eyrie.Store
import Eyrie.Survey

import Eyrie.Judge qualified as Judge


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
    -> IO
        ( Either
            (AppendFailure permission violation)
            (Done (Record s permission event state violation))
        )
createRecord given from at inRecord self signer draft = runExceptT do
    -- 根より前に登録された主体はないので、連名はありえない
    unless (Map.null (besides draft)) (throwE (Unplaced UnknownSigner))
    rootKey' <- lift (fresh 32 rootSecret)
    ready <-
        composed
            (Setting given from rootKey' Map.empty)
            (SignedBy signer Map.empty)
            ( \name -> Body inRecord name (forNew (digests given)) (RootBody rootKey' self (said draft) (aside draft))
            )
            ( \body inHand -> do
                shelf <- lift (newShelf given from at inRecord noDesk)
                either (Left . Unplaced) (Right . begun)
                    <$> Judge.evaluate (ruling given) (entriesFrom given shelf Set.empty Map.empty inHand) body
            )
    let
        path = CommitFile (named (readyKept ready))
    warned <- withExceptT refusal (ExceptT (establish at inRecord path (envelope ready)))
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
                , kept = Map.singleton (readyIdentity ready) (readyKept ready)
                , enrolled = readyEnrolled ready
                , files = Map.singleton path (BS.length (envelope ready))
                , unusable = []
                , unread = []
                , waiting = Map.empty
                , erasures = Set.empty
                , discards = noDiscards
                , openedAt = Whole
                , desk = noDesk
                }
            warned
        )
    where
        begun judged = Judge.Progress judged Map.empty Map.empty
        refusal = \case
            Taken -> Occupied
            Unestablished failure -> NotStored failure
            Unsure failure -> Uncertain failure


data NotEstablished
    = Taken
    | Unestablished StoreFailure
    | Unsure StoreFailure


establish :: Store -> RecordName -> Path -> ByteString -> IO (Either NotEstablished [Warning])
establish at inRecord path bytes = fmap (either (Left . Unestablished) id) . exclusively at $ \w -> runExceptT do
    present <-
        traverse (fmap found . withExceptT Unestablished . ExceptT . list at) [Top, Commits, Packs]
    unless (all Set.null present) (throwE Taken)
    withExceptT Unestablished (ExceptT (createNew w path bytes)) >>= \case
        Created -> pure ()
        AlreadyThere -> throwE Taken
        MayVanish failure -> throwE (Unsure failure)
    either (pure . LabelUnwritten) (const []) <$> lift (replace w Label (labelBytes inRecord))


data AdoptFailure
    = -- | 渡されたダイジェストの根が、届いたものの中にない。何も置いていない
      RootNotAmong
    | -- | 根が見つからず、鍵がなくて開けない封筒がある。その鍵の名前
      RootLocked KeyName
    | AdoptKeysClosed KeyFailure
    | -- | その場所には、すでに何かがある
      PlaceTaken
    | AdoptNotStored StoreFailure
    | -- | 根が正しくない
      RootUnfit OpenFailure
    | -- | 根は置いた。開いてから、残りを取り込めばよい
      RestNotImported ImportFailure
    deriving stock (Eq, Show)


{- | ほかの端末の記録を、空の場所に受け取り始める（FR-EYR-045）。

根のダイジェストは、招待などの確かな経路で受け取って渡す。先に届いたというだけで、偽の履歴を受け入れないためである。
-}
adoptRecord
    :: (Eq violation, Ord permission)
    => Application permission event state violation
    -> Custody
    -> Store
    -> RecordName
    -> CommitId
    -> [ByteString]
    -> IO (Either AdoptFailure (Done (Imported s permission event state violation)))
adoptRecord given from at inRecord rootId envelopes = runExceptT do
    ring <- lift (keyRing given from)
    opened <-
        traverse (\e -> (e,) <$> withExceptT AdoptKeysClosed (ExceptT (openOne ring inRecord e))) envelopes
    (bytes, root) <- case [(e, c) | (e, Opened _ c) <- opened, identityOf c == rootId] of
        one : _ -> pure one
        [] -> throwE (maybe RootNotAmong RootLocked (asum [Just key | (_, Locked key) <- opened]))
    let
        path = CommitFile (bodyName (bodyOf root))
    Done start _ <-
        withExceptT
            RootUnfit
            ( ExceptT
                ( assembled
                    given
                    from
                    at
                    Whole
                    (onlyRoot path bytes root)
                    (entriesOf given (Map.singleton rootId root))
                )
            )
    warned <- withExceptT refusal (ExceptT (establish at inRecord path bytes))
    Done imported more <- withExceptT RestNotImported (ExceptT (importCommits start envelopes))
    pure (Done imported (warned <> more))
    where
        onlyRoot path bytes root =
            Survey {
                surveyed = inRecord
                , labelled = True
                , otherFiles = []
                , commits =
                    Map.singleton rootId (sketch given (Map.singleton path (valuesHeld (bodyOf root))) root)
                , interrupted = False
                , closed = []
                , sizes = Map.singleton path (BS.length bytes)
                , undecided = Map.empty
                , letGo = Just noDiscards
                , copyist = Nothing
                , fromCopies = Map.empty
                , uncopied = Map.empty
                , idleCopies = Set.empty
                }
        refusal = \case
            Taken -> PlaceTaken
            Unestablished failure -> AdoptNotStored failure
            Unsure failure -> AdoptNotStored failure
