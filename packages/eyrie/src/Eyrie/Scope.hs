{- | 記録を開いて使う範囲を、一つの関数に囲む（設計書 7.2、FR-EYR-094）。

渡す関数は、どの目印 @s@ でも働かなければならない。だから、別の記録の参照は渡せず、記録も参照も、関数の外へ持ち出せない。
外へ返すのは、識別子や計算した結果にする。
-}
module Eyrie.Scope
    ( withRecord
    , withNewRecord
    , withAdoptedRecord
    )
where

import Data.ByteString (ByteString)

import Eyrie.Application
import Eyrie.Commit
import Eyrie.Compose
import Eyrie.Establish
import Eyrie.Import
import Eyrie.Name
import Eyrie.Open
import Eyrie.Record
import Eyrie.Store


-- | 確かめる深さを選んで開く（FR-EYR-063）。端末の鍵か 'copying' がなければ、どれを選んでも 'Whole' になる。
withRecord
    :: (Eq violation, Ord permission)
    => Depth
    -> Application permission event state violation
    -> Custody
    -> Store
    -> (forall s. Done (Record s permission event state violation) -> IO a)
    -> IO (Either OpenFailure a)
withRecord depth app keys at act = openRecordTo depth app keys at >>= traverse act


-- | 空の場所に記録を作り、続けて使う。著者は、根の中のイベントの番号で指す。
withNewRecord
    :: (Eq violation, Ord permission)
    => Application permission event state violation
    -> Custody
    -> Store
    -> RecordName
    -> Int
    -> Signer
    -> Draft
    -> (forall s. Done (Record s permission event state violation) -> IO a)
    -> IO (Either (AppendFailure permission violation) a)
withNewRecord app keys at name self signer draft act =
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
