-- | 開いた記録（設計書 7.2）。値なので、追記しても古い値は変わらない（FR-EYR-095）。
module Eyrie.Record
    ( Record (..)
    , Depth (..)
    , Desk (..)
    , noDesk
    , Kept (..)
    , Held (..)
    , Need (..)
    , stillNeeding
    , Trouble (..)
    , Done (..)
    , Warning (..)
    , CallbackFailed (..)
    , guarding
    , notCallback
    , worked
    , finished
    , position
    , heads
    , CommitRef (..)
    , locate
    , verdictsOf
    , troubles
    , declared
    , owed
    , erasedNumbers
    , notArrived
    , everyKept
    )
where

import Control.Exception
    ( Exception
    , SomeAsyncException (..)
    , SomeException
    , evaluate
    , fromException
    , throwIO
    , try
    )
import Data.IntSet (IntSet)
import Data.Map.Strict (Map)
import Data.Set (Set)

import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Application
import Eyrie.Commit
import Eyrie.Failure
import Eyrie.Format.Commit (Rejection)
import Eyrie.Format.Discards
import Eyrie.Format.Envelope (DeviceKey)
import Eyrie.History (Defect)
import Eyrie.Interpret (Unknown)
import Eyrie.Judge (adoptedHeads, judgements, reading)
import Eyrie.Judge.Judgement
import Eyrie.Name
import Eyrie.Store

import Eyrie.Judge qualified as Judge


{- | 開いた記録。@s@ は、開くたびに違う型になる目印で、別の記録の 'CommitRef' を渡せないようにする（FR-EYR-094）。
追記や取り込みで得た新しい値には、同じ目印が付く。
-}
data Record s permission event state violation = Record {
    application :: !(Application permission event state violation)
    , custody :: !Custody
    , store :: !Store
    , label :: !RecordName
    , rootOf :: !CommitId
    -- ^ 根。記録の同一性（EI-2）
    , secret :: !RootSecret
    , calculated :: !(Judge.Evaluation permission state violation)
    , kept :: !(Map CommitId Kept)
    , enrolled :: !(Map Principal event)
    , files :: !(Map Path Int)
    -- ^ 開いたときと、その後に自分が書いたファイルの大きさ。これにないものは、ほかの書き手のもの
    , unusable :: ![Trouble]
    -- ^ ファイルの破損など。'unread' の分は含まない
    , unread :: ![(Footprint permission, Kept)]
    -- ^ 署名は正しいが、知らない型を含むので採否を決められないものと、その子孫。親が先
    , waiting :: !(Map Path Held)
    , erasures :: !(Set ValueRef)
    -- ^ 採用された、抹消の宣言
    , discards :: !Discards
    -- ^ 前に捨てたもの。後で受け取り直して、いまは持っているものも含む
    , openedAt :: !Depth
    -- ^ どこまで確かめて開いたか。写しを使えなければ、'Whole' になる
    , desk :: !Desk
    }


-- | 開くときに、どこまで確かめるか（FR-EYR-063）。
data Depth
    = -- | すべてのファイルのハッシュを、写しに刻んだものと比べる。違うものと新しいものは、復号して確かめる
      Compared
    | -- | まとめたファイルは、名前だけを比べる。読んでいないファイルの改変は、見つからない
      Listed
    | -- | 写しを使わず、すべてを復号して確かめる
      Whole
    deriving stock (Bounded, Enum, Eq, Show)


-- | 本文の写しの在りか。元のファイルごとの、写しの名前。
data Desk = Desk {
    deskKeyOf :: !(Maybe DeviceKey)
    , copied :: !(Map Path Name)
    }


noDesk :: Desk
noDesk = Desk Nothing Map.empty


-- | 一つのコミットについて、メモリに持つもの。本文は持たない（NFR-EYR-001）。
data Kept = Kept {
    named :: !Name
    , strange :: !(Maybe Unknown)
    -- ^ 利用側が知らない型を含む。採用されていれば、履歴に入れたまま使うことはない
    , declares :: !(Set ValueRef)
    -- ^ 抹消の宣言
    , valueCount :: !Int
    , copies :: !(Map Path IntSet)
    -- ^ 置いてあるファイルと、そこに中身がある値の番号
    }


-- | 届いたが、まだ確かめられないもの。
data Held = Held {
    heldAs :: !(Maybe CommitId)
    , need :: !Need
    , heldSize :: !Int
    }
    deriving stock (Eq, Show)


data Need
    = -- | 足りない親。すべて届いたら、確かめる
      Parents (Set CommitId)
    | Key KeyName
    | -- | 新しい版のeyrieか利用側が要る。開き直したときに試す
      Upgrade
    deriving stock (Eq, Show)


-- | 届いた親は、待つものから除く。
stillNeeding :: (CommitId -> Bool) -> Held -> Held
stillNeeding isHere' held = case need held of
    Parents parents -> held {need = Parents (Set.filter (not . isHere') parents)}
    _ -> held


-- | 使えなかったもの。一つでもあれば、読めても書けない（FR-EYR-101）。
data Trouble
    = -- | 封筒かファイルを読めない
      Unreadable Path Unreadable
    | -- | 壊れてはいない。鍵を持っていない
      NoKey Path KeyName
    | -- | 署名が合わない、または統合が親から作り直したものと違う
      Rejected CommitId Rejection
    | -- | 利用側が知らない型のイベント。失効を見落としているかもしれない
      NotUnderstood CommitId Unknown
    | -- | 親が欠けているか、親を使えなかった
      Orphaned CommitId (Set CommitId)
    | Misplaced CommitId Defect
    deriving stock (Eq, Show)


-- | 済んだ操作の結果。確定した後の失敗は、警告として添える（FR-EYR-040）。
data Done a = Done {
    result :: a
    , warnings :: [Warning]
    }
    deriving stock Functor


data Warning
    = {- | 抹消の宣言は確定した。値を消す作業は、次に開いたときに続ける
      保存先の失敗でなければ、値のあるコミットを開けなかった（鍵がない、壊れている）
      -}
      ErasureUnfinished (Maybe StoreFailure)
    | {- | 待機・隔離の中に、抹消した値を持つかもしれない、開けない写しがある。その数

      鍵が届いた後に開き直すと、調べ直す
      -}
      ErasureUnchecked Int
    | -- | 抹消した値を除けないので、渡さなかった記録。その子孫も渡していない
      ErasureWithheld [CommitId]
    | PackingUnfinished StoreFailure
    | -- | 保留か隔離に置けなかった、または片付けられなかった。履歴には関わらない
      AsideUnwritten StoreFailure
    | LabelUnwritten StoreFailure
    | -- | 捨てたコミットの一覧を読めない。採否には関わらない
      DiscardsUnread
    | -- | 捨てる作業が途中で止まった。次に開いたときに続ける
      DiscardingUnfinished StoreFailure
    | -- | 前の書き手が途中で止まった跡を、片付けられなかった
      LeftUnsettled StoreFailure
    | -- | 写しを書けなかった。次に開くときも、時間がかかる
      CopiesUnwritten StoreFailure
    | -- | 端末の鍵の置き場を読めず、写しを使わなかった
      CopiesUnused KeyFailure
    | -- | eyrie が作らないファイル。触らない
      Strays [Place]
    deriving stock (Eq, Show)


-- | 利用側の関数が例外を投げた。例外の中身は、値を含みうるので持たない（FR-EYR-097）。
data CallbackFailed = CallbackFailed
    deriving stock (Eq, Show)


-- | 非同期例外と、'notCallback' で囲んだものの例外は、そのまま伝える（FR-EYR-066）。
guarding :: IO a -> IO (Either CallbackFailed a)
guarding act = try (act >>= evaluate) >>= either caught (pure . Right)
    where
        caught (e :: SomeException)
            | Just (SomeAsyncException _) <- fromException e = throwIO e
            | Just (NotFromCallback cause) <- fromException e = throwIO cause
            | otherwise = pure (Left CallbackFailed)


-- | 採否の計算の途中で、保存先や鍵の置き場を使うときに囲む。その例外を、利用側の純粋な関数の例外と取り違えないため。
notCallback :: IO a -> IO a
notCallback act = try act >>= either (throwIO . NotFromCallback) pure


newtype NotFromCallback = NotFromCallback SomeException
    deriving stock Show


instance Exception NotFromCallback


{- | 合わせた状態の外側まで、計算しておく。採否と途中の状態は、計算した時点で済んでいる。先に済ませないと、利用側の関数の
例外が、開いた後や書いた後に現れる。状態の中まで済むかは、利用側の型（正格な欄）による
-}
worked :: Judge.Progress permission state violation -> Judge.Progress permission state violation
worked progress = case reading (Judge.evaluation progress) of
    Agreed _ s -> s `seq` progress
    Conflicted _ -> progress


{- | 記録の値を、利用側の関数がもう呼ばれない所まで計算しておく。開いた後や取り込んだ後に、値を見ただけで例外が現れない
ようにする。イベントと状態の中まで済むかは、利用側の型による
-}
finished :: Record s permission event state violation -> Record s permission event state violation
finished r =
    foldr seq () (kept r)
        `seq` foldr (seq . snd) () (unread r)
        `seq` foldr seq () (enrolled r)
        `seq` foldr seq () (unusable r)
        `seq` erasures r
        `seq` r


-- | 採用された先端。追記の親になる。
position :: Record s permission event state violation -> Set (CommitRef s)
position = Set.map CommitRef . heads


heads :: Record s permission event state violation -> Set CommitId
heads = adoptedHeads . calculated


{- | この記録にあるコミット。'position' か 'locate' からだけ得られる。

識別子そのものは、どの記録のものかを型に持たない。イベントの中や、ほかの端末から受け取ったものは、'locate' で確かめてから使う。
-}
newtype CommitRef s = CommitRef {refersTo :: CommitId}
    deriving stock (Eq, Ord, Show)


-- 目印を 'Data.Coerce.coerce' で付け替えられないようにする
type role CommitRef nominal


type role Record nominal nominal nominal nominal nominal


-- | この記録の履歴にあれば、参照にする。除外されたものも含む。
locate :: Record s permission event state violation -> CommitId -> Maybe (CommitRef s)
locate r i = CommitRef i <$ Map.lookup i (kept r)


verdictsOf
    :: Record s permission event state violation -> Map CommitId (Judgement permission violation)
verdictsOf = judgements . calculated


troubles :: Record s permission event state violation -> [Trouble]
troubles r =
    unusable r
        <> [ maybe (Orphaned i missing) (NotUnderstood i) (strange k)
           | (f, k) <- unread r
           , let
                i = identity f
                missing = Set.filter (`Set.member` out) (Set.fromList (parentsOf (lineage f)))
           ]
    where
        out = Set.fromList [identity f | (f, _) <- unread r]


-- | 採否を決められないものも含む、履歴のすべて。
everyKept :: Record s permission event state violation -> Map CommitId Kept
everyKept r = Map.union (kept r) (Map.fromList [(identity f, k) | (f, k) <- unread r])


-- | 採用されたコミットの宣言だけを数える。
declared :: Judge.Evaluation permission state violation -> Map CommitId Kept -> Set ValueRef
declared judged known =
    foldMap
        declares
        (Map.restrictKeys known (Map.keysSet (Map.filter isAdopted (judgements judged))))


erasedNumbers :: Set ValueRef -> Map CommitId IntSet
erasedNumbers refs =
    Map.fromListWith IntSet.union [(valueIn v, IntSet.singleton (valueNumber v)) | v <- Set.toList refs]


-- | 宣言があるのに、まだファイルに残っている値。
owed :: Record s permission event state violation -> Map CommitId IntSet
owed r = Map.filter (not . IntSet.null) (Map.intersectionWith still (kept r) (erasedNumbers (erasures r)))
    where
        still k numbers = IntSet.intersection numbers (IntSet.unions (Map.elems (copies k)))


-- | 宣言がないのに、中身のない値。抹消とは呼ばない（設計書 2.6）。
notArrived :: Record s permission event state violation -> Set ValueRef
notArrived r =
    Set.difference
        ( Set.fromList
            [ ValueRef i n
            | (i, k) <- Map.toList (kept r)
            , n <- [0 .. valueCount k - 1]
            , IntSet.notMember n (IntSet.unions (Map.elems (copies k)))
            ]
        )
        (erasures r)
