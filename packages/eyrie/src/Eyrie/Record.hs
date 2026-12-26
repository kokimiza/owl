-- | 開いた記録（設計書 7.2）。値なので、追記しても古い値は変わらない（FR-EYR-095）。
module Eyrie.Record
    ( Record (..)
    , Kept (..)
    , Held (..)
    , Need (..)
    , stillNeeding
    , Trouble (..)
    , Done (..)
    , Warning (..)
    , CallbackFailed (..)
    , guarding
    , worked
    , finished
    , position
    , verdictsOf
    , troubles
    , declared
    , declaredBy
    , owed
    , erasedNumbers
    , notArrived
    , entryOf
    , everyKept
    , lookupEntry
    , methods
    )
where

import Control.Exception
    ( SomeAsyncException (..)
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
import Eyrie.Digest
import Eyrie.Failure
import Eyrie.Format.Commit (Rejection)
import Eyrie.Format.Discards
import Eyrie.History (Defect)
import Eyrie.Interpret (Unknown)
import Eyrie.Judge (adoptedHeads, judgements, reading)
import Eyrie.Judge.Judgement
import Eyrie.Name
import Eyrie.Store

import Eyrie.Judge qualified as Judge


data Record permission event state violation = Record {
    application :: Application permission event state violation
    , custody :: Custody
    , store :: Store
    , label :: RecordName
    , rootOf :: CommitId
    -- ^ 根。記録の同一性（EI-2）
    , secret :: RootSecret
    , calculated :: Judge.Evaluation permission state violation
    , kept :: Map CommitId (Kept event)
    , enrolled :: Map Principal event
    , files :: Map Path Int
    -- ^ 開いたときと、その後に自分が書いたファイルの大きさ。これにないものは、ほかの書き手のもの
    , unusable :: [Trouble]
    -- ^ ファイルの破損など。'unread' の分は含まない
    , unread :: [(Footprint permission, Kept event)]
    -- ^ 署名は正しいが、知らない型を含むので採否を決められないものと、その子孫。親が先
    , waiting :: Map Path Held
    , erasures :: Set ValueRef
    -- ^ 採用された、抹消の宣言
    , discards :: Discards
    -- ^ 前に捨てたもの。後で受け取り直して、いまは持っているものも含む
    }


data Kept event = Kept {
    named :: Name
    , strange :: Maybe Unknown
    -- ^ 利用側が知らない型を含む。採用されていれば、履歴に入れたまま使うことはない
    , told :: Maybe (Entry event)
    , valueCount :: Int
    , copies :: Map Path IntSet
    -- ^ 置いてあるファイルと、そこに中身がある値の番号
    }


-- | 届いたが、まだ確かめられないもの。
data Held = Held {
    heldAs :: Maybe CommitId
    , need :: Need
    , heldSize :: Int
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
    | -- | eyrie が作らないファイル。触らない
      Strays [FilePath]
    deriving stock (Eq, Show)


-- | 利用側の関数が例外を投げた。例外の中身は、値を含みうるので持たない（FR-EYR-097）。
data CallbackFailed = CallbackFailed
    deriving stock (Eq, Show)


-- | 非同期例外は、そのまま伝える（FR-EYR-066）。
guarding :: IO a -> IO (Either CallbackFailed a)
guarding act = try (act >>= evaluate) >>= either caught (pure . Right)
    where
        caught (e :: SomeException) = case fromException e of
            Just (SomeAsyncException _) -> throwIO e
            Nothing -> pure (Left CallbackFailed)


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
finished :: Record permission event state violation -> Record permission event state violation
finished r =
    foldr (seq . heard) () (kept r)
        `seq` foldr (seq . heard . snd) () (unread r)
        `seq` foldr seq () (enrolled r)
        `seq` foldr seq () (unusable r)
        `seq` erasures r
        `seq` r
    where
        heard k = foldr (\e done -> foldr seq done (spoken e)) () (told k)


methods :: Methods
methods = standardMethods


-- | 採用された先端。追記の親になる。
position :: Record permission event state violation -> Set CommitId
position = adoptedHeads . calculated


verdictsOf
    :: Record permission event state violation -> Map CommitId (Judgement permission violation)
verdictsOf = judgements . calculated


troubles :: Record permission event state violation -> [Trouble]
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
everyKept :: Record permission event state violation -> Map CommitId (Kept event)
everyKept r = Map.union (kept r) (Map.fromList [(identity f, k) | (f, k) <- unread r])


lookupEntry :: Map CommitId (Kept event) -> CommitId -> Maybe (Entry event)
lookupEntry known i = Map.lookup i known >>= told


entryOf :: Record permission event state violation -> CommitId -> Maybe (Entry event)
entryOf r i = Map.lookup i (kept r) >>= \k -> if strange k == Nothing then told k else Nothing


-- | 採用されたコミットの宣言だけを数える。
declared
    :: Application permission event state violation
    -> Judge.Evaluation permission state violation
    -> Map CommitId (Kept event)
    -> Set ValueRef
declared app judged known =
    foldMap
        (foldMap (declaredBy app) . told)
        (Map.restrictKeys known (Map.keysSet (Map.filter isAdopted (judgements judged))))


declaredBy :: Application permission event state violation -> Entry event -> Set ValueRef
declaredBy app = foldMap (erases app) . spoken


erasedNumbers :: Set ValueRef -> Map CommitId IntSet
erasedNumbers refs =
    Map.fromListWith IntSet.union [(valueIn v, IntSet.singleton (valueNumber v)) | v <- Set.toList refs]


-- | 宣言があるのに、まだファイルに残っている値。
owed :: Record permission event state violation -> Map CommitId IntSet
owed r = Map.filter (not . IntSet.null) (Map.intersectionWith still (kept r) (erasedNumbers (erasures r)))
    where
        still k numbers = IntSet.intersection numbers (IntSet.unions (Map.elems (copies k)))


-- | 宣言がないのに、中身のない値。抹消とは呼ばない（設計書 2.6）。
notArrived :: Record permission event state violation -> Set ValueRef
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
