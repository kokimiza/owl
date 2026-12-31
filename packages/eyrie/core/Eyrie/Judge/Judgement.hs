-- | 採否と、合わない先端の値（設計書 3.6・3.7）。
module Eyrie.Judge.Judgement
    ( Rule (..)
    , Standpoint (..)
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
import Eyrie.Judge.Authority (Authority, Refusal)


{- | 第 3 層で使う、利用側の規則。純粋で、すべての入力に値を返すこと（FR-EYR-065）。

並行する二つのコミットが、同じ状態に対してどちらも正しいなら、続けて当てた結果は、順を入れ替えても同じでなければならない
（どちらの順でも落ちるか、どちらの順でも通って同じ状態になるか）。

@step@ には、コミットを書いた者の立場も渡す。値を書き換える操作は、入れ替えるとどちらの順でも通り、後の値が残る。書き換えた
コミットを状態に控え、それを知らずに書いたコミットを断れば、並行する書き換えは競合になる。
-}
data Rule permission commit state violation
    = Rule {
        start :: state
        , step :: Standpoint permission -> commit -> state -> Either violation state
        }
    | {- | 採用されると仮定したときの状態を先に作れる規則。予測できない記録は Nothing。
      step が成功した場合、その状態と予測は必ず一致すること。採否は常に step で決める。
      -}
      Predictable {
        start :: state
        , step :: Standpoint permission -> commit -> state -> Either violation state
        , predict :: Standpoint permission -> commit -> state -> Maybe state
        }


-- | コミットを書いた者の立場。
data Standpoint permission = Standpoint {
    self :: CommitId
    , knows :: CommitId -> Bool
    -- ^ そのコミットを祖先に持つか。祖先だけで決まるので、どの端末でも、いつ計算しても同じになる
    , authority :: Authority permission
    {- ^ 書いた時点の、権限の状態。自分の支配イベントと、使い切りは含まない。これも祖先だけで決まる。状態に積み上げた登録とは
    違うことがある。解決で外した分岐の登録と失効も、ここでは効いている（FR-EYR-115）
    -}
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
    | -- | 頼る主体の中に、採用されていないコミットが登録したものがある（FR-EYR-144）
      Unfounded (NonEmpty Principal)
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
    | -- | 前のコミットが、後の解決を知らずに、それが外したコミットの上に書かれている
      BuiltOnDropped CommitId CommitId
    | -- | 一度だけ使える主体が、並行する二つのコミットで使われている。どちらが本人かは、記録からは決まらない（FR-EYR-132）
      UsedTwice Principal CommitId CommitId
    deriving stock (Eq, Show)


data Conflict state violation = Conflict {
    clash :: !(Clash violation)
    , clashing :: ![(CommitId, CommitId, Clash violation)]
    -- ^ 合わない組。三つ以上を合わせて初めて落ちるときは、空になる
    , branches :: !(Map CommitId state)
    , parted :: !Divergence
    }
    deriving stock (Eq, Show)


-- | 採用された先端を合わせた結果。合わなければ、一つの状態に見せかけない（FR-EYR-052）。
data Reading state violation
    = Agreed !(Set CommitId) !state
    | Conflicted !(Conflict state violation)
    deriving stock (Eq, Show)
