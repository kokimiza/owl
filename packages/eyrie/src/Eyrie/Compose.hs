-- | 書く直前まで用意する。本文を作り、採否を確かめ、鍵を選び、署名し、封をする（設計書 4.3）。
module Eyrie.Compose
    ( Setting (..)
    , Judging
    , Writing
    , AppendFailure (..)
    , Signing (..)
    , Ready (..)
    , composed
    )
where

import Control.Monad (when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT, throwE)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Foldable (asum, toList, traverse_)
import Data.Map.Strict (Map)
import Data.Set (Set)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Application
import Eyrie.Commit
import Eyrie.Digest
import Eyrie.Document hiding (Fields)
import Eyrie.Envelopes
import Eyrie.Failure
import Eyrie.Format.Body
import Eyrie.Format.Commit
import Eyrie.Format.Signature
import Eyrie.History (Defect (..))
import Eyrie.Interpret
import Eyrie.Judge.Judgement
import Eyrie.Name
import Eyrie.Record
import Eyrie.Shelf
import Eyrie.Store

import Eyrie.Judge qualified as Judge


data AppendFailure permission violation
    = -- | 開いた後に、ほかの書き手が進めた。開き直して、判断からやり直す
      HeadsMoved
    | -- | 採用された先端ではない
      NotAHead
    | -- | 採用された先端が一つしかないので、合わせるものがない
      NothingToJoin
    | -- | 除外されたコミットではない。追記するなら 'Eyrie.Append.append' を使う
      NotExcluded
    | -- | 裏書きしても採用されない。境界の外ではなく、規則か権限で断られている（FR-EYR-145）
      NotRestorable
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
    | -- | 著者か連名の署名が、登録した鍵のものではない
      WrongSigner Rejection
    | NotStored StoreFailure
    | {- | 書いたものは見えているが、電源断で消えるかもしれない。同じ内容をもう一度書くと二重になりうるので、開き直して
      確かめる
      -}
      Uncertain StoreFailure
    | -- | 新しい記録を作る場所に、すでに何かがある
      Occupied
    | CallbackRaised
    | -- | 前からある本文を読み直せない
      HistoryUnread Misread
    | -- | 起きないはずのこと。eyrie の不具合
      Impossible
    deriving stock (Eq, Show)


type Writing permission violation = ExceptT (AppendFailure permission violation) IO


-- | 書く前の記録。新しい記録を作るときは、空である。
data Setting permission event state violation = Setting {
    app :: Application permission event state violation
    , keys :: Custody
    , rootKey :: RootSecret
    , already :: Map Principal event
    }


-- | 書こうとするコミットを加えて、採否を計算する。その中身は、まだファイルにないので、一緒に渡す。
type Judging permission event state violation =
    Footprint permission
    -> Map CommitId (Entry event)
    -> ExceptT
        Misread
        IO
        (Either (AppendFailure permission violation) (Judge.Progress permission state violation))


data Signing
    = -- | 著者と、連名で署名する主体。本文の順に並べる
      SignedBy Signer [Signer]
    | -- | 統合は署名を持たない（FR-EYR-029）。鍵だけは、書く主体が使ってよいものから選ぶ
      UnsignedFrom Principal


data Ready permission event state violation = Ready {
    envelope :: ByteString
    , readyKept :: Kept
    , readyIdentity :: CommitId
    , readyEnrolled :: Map Principal event
    , readyProgress :: Judge.Progress permission state violation
    }


{- | 採否と鍵は、このコミットを加えた履歴で決める。書いた後に開き直したときと、同じ計算になる（FR-EYR-048）。

本文は、乱数の名前を受け取って作る。統合の名前は親から決まるので、受け取った名前を使わない。
-}
composed
    :: Ord permission
    => Setting permission event state violation
    -> Signing
    -> (Name -> Body Plain)
    -> Judging permission event state violation
    -> Writing permission violation (Ready permission event state violation)
composed setting signing bodyFor judge = do
    body <- lift (fresh 16 mkName >>= traverse salted . bodyFor)
    unsigned <- except (first Unwritten (prepare (methods (digests (app setting))) body))
    let
        here = preparedIdentity unsigned
        written = preparedBody unsigned
        name = bodyName written
    understood <- raised (either (Left . Unread) Right (interpret (app setting) here written))
    let
        mine =
            Kept
                name
                Nothing
                (foldMap (foldMap (erases (app setting)) . spoken) (entry understood))
                (length written)
                (Map.singleton (CommitFile name) (valuesHeld written))
        enrolled' = Map.union (enrolments (app setting) understood) (already setting)
    let
        judging =
            judge (footprint understood) (foldMap (Map.singleton here) (entry understood))
                >>= traverse (\judged -> pure $! worked judged)
    progress <-
        ExceptT
            ( either (\CallbackFailed -> Left CallbackRaised) (first HistoryUnread)
                <$> guarding (runExceptT judging)
            )
            >>= either throwE pure
    traverse_ (throwE . Unplaced) (Map.lookup here (Judge.refusedEntry progress))
    case Judge.judgementOf (Judge.evaluation progress) here of
        Just Adopted -> pure ()
        Just judgement -> throwE (NotAdopted judgement)
        Nothing -> throwE Impossible
    leading <- case signing of
        UnsignedFrom who -> pure who
        SignedBy _ _ -> maybe (throwE Impossible) (pure . author) (signedBy (lineage (footprint understood)))
    key <- keyFrom (Judge.currentKeys leading here (Judge.evaluation progress))
    signatures <- case signing of
        UnsignedFrom _ -> pure []
        SignedBy signer others -> traverse (signed here) (signer : others)
    closed <- maybe (throwE Impossible) pure (close signatures unsigned)
    let
        checking who message = maybe (const Forged) (\e -> checkSignature (app setting) e message) (Map.lookup who enrolled')
    checked <- raised (first WrongSigner (verify (rootKey setting) checking closed))
    nonce <- lift (fresh 24 mkNonce)
    bytes <- except (first Unwritten (sealCommit key nonce checked))
    pure (Ready bytes mine here (enrolments (app setting) understood) progress)
    where
        signed here signer =
            Signature (scheme signer)
                <$> ExceptT (first NotSigned <$> sign signer (messageOf (scheme signer) here))
        salted value = (,value) <$> fresh 32 mkSalt
        raised :: Either (AppendFailure permission violation) a -> Writing permission violation a
        raised = ExceptT . fmap (either (\CallbackFailed -> Left CallbackRaised) id) . guarding . pure
        keyFrom names = do
            when (Set.null names) (throwE NoSafeKey)
            held <-
                traverse (\name -> ExceptT (first KeysUnread <$> findKey (keys setting) name)) (toList names)
            maybe (throwE (KeysMissing names)) pure (asum held)
