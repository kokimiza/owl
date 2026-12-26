-- | 採否と、合わない先端の値（設計書 3.6・3.7）。
module Eyrie.Judge.Judgement
    ( Rule (..)
    , Judgement (..)
    , isAdopted
    , Clash (..)
    , Conflict (..)
    , Reading (..)
    )
where

import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Set (Set)

import Eyrie.Commit
import Eyrie.History (Divergence)
import Eyrie.Judge.Authority (Refusal)


{- | 第 3 層で使う、利用側の規則。純粋で、すべての入力に値を返すこと（FR-EYR-065）。

並行する二つのコミットが、同じ状態に対してどちらも正しいなら、続けて当てた結果は、順を入れ替えても同じでなければならない
（どちらの順でも落ちるか、どちらの順でも通って同じ状態になるか）。
-}
data Rule commit state violation = Rule {
    start :: state
    , step :: commit -> state -> Either violation state
    }


data Judgement permission violation
    = Adopted
    | -- | 書いた時点で、書いてよくなかった
      Unauthorised (NonEmpty (Refusal permission))
    | -- | 失効・縮小の境界の外。原因の失効・縮小
      BeyondBoundary (NonEmpty CommitId)
    | -- | 書いた時点の状態に対して正しくない
      Violates violation
    | -- | 合わない先端を合わせている
      DoesNotJoin (Clash violation)
    | -- | 祖先でないものを外したか、外したものに頼るコミットを残した
      MisplacedDrops (Set CommitId)
    | -- | 親が採用されていない統合・解決か、合わせた状態のない親を持つコミット
      Groundless CommitId
    deriving stock (Eq, Show)


isAdopted :: Judgement permission violation -> Bool
isAdopted = \case
    Adopted -> True
    _ -> False


data Clash violation
    = -- | この先端の状態に、このコミットを当てると落ちる。土台がなければ、最初から当てて落ちた
      Refuses (Maybe CommitId) CommitId violation
    | -- | 並行する二つの解決の選択が違う
      Disagree CommitId CommitId
    deriving stock (Eq, Show)


data Conflict state violation = Conflict {
    clash :: Clash violation
    , clashing :: [(CommitId, CommitId, Clash violation)]
    -- ^ 合わない組。三つ以上を合わせて初めて落ちるときは、空になる
    , branches :: Map CommitId state
    , parted :: Divergence
    }
    deriving stock (Eq, Show)


-- | 採用された先端を合わせた結果。合わなければ、一つの状態に見せかけない（FR-EYR-052）。
data Reading state violation
    = Agreed (Set CommitId) state
    | Conflicted (Conflict state violation)
    deriving stock (Eq, Show)
