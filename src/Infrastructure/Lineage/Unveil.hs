{- | 状態やイベントの中の目印（'markOf'）を、実際の文に置き換える（packages/eyrie/docs/design/08-owl.md 8.11）。

規則には、抹消できる値の中身を渡さず、目印だけを渡す。画面と帳票には文が要るので、判断を終えた後の状態に文を戻す。戻した
状態を、規則の入力にはしない。端末によって残っている値が違い、採否が食い違うためである。
-}
module Infrastructure.Lineage.Unveil
    ( Wording
    , wordingFrom
    , wordingIn
    , keepValues
    , unveil
    , erasedText
    , missingText
    )
where

import Data.Data (Data, cast, gfoldl)
import Data.IntMap.Strict (IntMap)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Text (Text)
import Eyrie

import Data.IntMap.Strict qualified as IntMap
import Data.Map.Strict qualified as Map

import Infrastructure.Codec.Document (markOf, writtenText)


-- | 目印から文を引く表。
newtype Wording = Wording (Map Text Text)


-- | 抹消した値の代わりに示す文字列。
erasedText :: Text
erasedText = "REDACTED"


-- | 抹消の宣言がないのに、まだ届いていない値の代わりに示す文字列。抹消したようには見せない。
missingText :: Text
missingText = "NOT-RECEIVED"


-- | 抹消した値、届いていない値、読めた値から作る。読めても、抹消の宣言があれば見せない。
wordingFrom :: Set ValueRef -> Set ValueRef -> Map ValueRef Text -> Wording
wordingFrom erased missing found =
    Wording
        ( Map.mapKeys
            markOf
            (Map.unions [Map.fromSet (const erasedText) erased, found, Map.fromSet (const missingText) missing])
        )


-- | 記録のすべての値を読む。
wordingIn :: Record s permission event state violation -> IO (Either Misread Wording)
wordingIn r =
    fmap (wordingFrom (erasures r) (notArrived r)) <$> foldWithValues r (wholeRange r) gather Map.empty
    where
        gather found judged values = keepValues (identity (judgedFootprint judged)) values found


-- | 一つの記録の値を加える。
keepValues :: CommitId -> IntMap Plain -> Map ValueRef Text -> Map ValueRef Text
keepValues i values found = IntMap.foldlWithKey' keep found values
    where
        keep kept n = either (const kept) (\text -> Map.insert (ValueRef i n) text kept) . writtenText


{- | 目印を文に替える。表にない文字列は、そのまま残す。

途中の値を溜めないよう、組み立てるたびに計算する。
-}
unveil :: Data a => Wording -> a -> a
unveil wording@(Wording found) value = case cast value of
    Just text -> fromMaybe value (cast (Map.findWithDefault text text found))
    Nothing -> built (gfoldl part Built value)
    where
        part :: Data d => Built (d -> b) -> d -> Built b
        part (Built make) inner = let !shown = unveil wording inner in Built $! make shown


newtype Built a = Built {built :: a}
