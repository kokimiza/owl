{- | 記録を開いて使う範囲を、一つの関数に囲む（設計書 7.2、FR-EYR-094）。

渡す関数は、どの目印 @s@ でも働かなければならない。だから、別の記録の参照は渡せず、記録も参照も、関数の外へ持ち出せない。
外へ返すのは、識別子や計算した結果にする。
-}
module Eyrie.Scope
    ( withRecord
    , withRecordChoosing
    , Binding
    , bindRecord
    , Founder (..)
    , withNewRecord
    , withAdoptedRecord
    )
where

import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import Data.Set (Set)

import Data.Map.Strict qualified as Map

import Eyrie.Application
import Eyrie.Commit
import Eyrie.Compose
import Eyrie.Establish
import Eyrie.Import
import Eyrie.Name
import Eyrie.Open
import Eyrie.Record
import Eyrie.Store

import Eyrie.Judge qualified as Judge


-- | 開くたびに使う規則、鍵の取得方法、保存先。開いた記録は保持しない。
data Binding permission event state violation
    = Binding (Application permission event state violation) Custody Store


bindRecord
    :: Application permission event state violation
    -> Custody
    -> Store
    -> Binding permission event state violation
bindRecord = Binding


-- | 根のイベント列で著者を登録する位置（ゼロ起点）とその署名者。
data Founder = Founder {
    registrationIndex :: Int
    , foundingSigner :: Signer
    }


-- | 確かめる深さを選んで開く（FR-EYR-063）。端末の鍵か 'copying' がなければ、どれを選んでも 'Whole' になる。
withRecord
    :: (Eq violation, Ord permission)
    => Depth
    -> Binding permission event state violation
    -> (forall s. Done (Record s permission event state violation) -> IO a)
    -> IO (Either OpenFailure a)
withRecord depth (Binding app keys at) act = openRecordTo depth app keys at >>= traverse act


-- | 候補から選んだ使用だけを反映する。既に選択済みの規則を上書きしない。
withRecordChoosing
    :: (Eq violation, Ord permission)
    => Depth
    -> Binding permission event state violation
    -> (Map Principal (Set CommitId) -> IO (Either err (Map Principal CommitId)))
    -> (forall s. Done (Record s permission event state violation) -> IO a)
    -> IO (Either (SelectionFailure err) a)
withRecordChoosing depth (Binding app keys at) choose act
    | not (Map.null (Judge.chosen (ruling app))) = pure (Left AlreadySelected)
    | otherwise = openChoosing depth app keys at choose >>= traverse act


-- | 空の場所に記録を作り、続けて使う。著者は、根の中のイベントの番号で指す。
withNewRecord
    :: Ord permission
    => Binding permission event state violation
    -> RecordName
    -> Founder
    -> Draft
    -> (forall s. Done (Record s permission event state violation) -> IO a)
    -> IO (Either (AppendFailure permission violation) a)
withNewRecord (Binding app keys at) name (Founder self signer) draft act =
    createRecord app keys at name self signer draft >>= traverse act


-- | ほかの端末から受け取った記録を、空の場所に置き、続けて使う。根は、招きで受け取った識別子で確かめる。
withAdoptedRecord
    :: (Eq violation, Ord permission)
    => Application permission event state violation
    -> Custody
    -> Store
    -> RecordName
    -> CommitId
    -> [ByteString]
    -> (forall s. Done (Imported s permission event state violation) -> IO a)
    -> IO (Either AdoptFailure a)
withAdoptedRecord app keys at name rootId envelopes act =
    adoptRecord app keys at name rootId envelopes >>= traverse act
