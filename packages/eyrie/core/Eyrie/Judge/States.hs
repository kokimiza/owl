{- | 途中の状態を引く。持っていなければ、持っている祖先まで戻って計算し直す（設計書 3.10）。

どの状態を持っているかは速さだけの問題で、答えには影響しない。
-}
module Eyrie.Judge.States
    ( Verdicts (..)
    , noVerdicts
    , isAdoptedIn
    , isSoundIn
    , Source (..)
    , Reached
    , stateAt
    , joinedAt
    , stepOver
    , standpointOf
    )
where

import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, gets, modify')
import Data.IntMap.Strict (IntMap)
import Data.IntSet (IntSet)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)

import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.Set qualified as Set

import Eyrie.Commit
import Eyrie.History
import Eyrie.Judge.Authority
import Eyrie.Judge.Join
import Eyrie.Judge.Judgement


-- | これまでに決まった採否。
data Verdicts permission violation = Verdicts {
    verdicts :: !(IntMap (Judgement permission violation))
    , resolved :: !(IntMap Resolutions)
    -- ^ 自分を含む祖先にある、採用された解決
    }


noVerdicts :: Verdicts permission violation
noVerdicts = Verdicts IntMap.empty IntMap.empty


isAdoptedIn :: History permission -> Verdicts permission violation -> CommitId -> Bool
isAdoptedIn h known i = any isAdopted (numberOf h i >>= \n -> IntMap.lookup n (verdicts known))


-- | 登録したコミットが採用されていて、無いものとして扱われてもいない（FR-EYR-144・146）。
isSoundIn
    :: History permission -> Standing permission -> Verdicts permission violation -> Principal -> Bool
isSoundIn h standing known p = Set.notMember p (muted standing) && isAdoptedIn h known (enrolledIn p)


-- | 規則と、イベントの読み方。
data Source permission commit state violation m = Source {
    sourceRule :: Rule permission commit state violation
    , fetch :: CommitId -> m commit
    , source :: History permission
    , contests :: Map Principal IntSet
    -- ^ 一度だけ使える主体の、二つ以上ある使用
    , standings :: Standing permission
    }


-- | 持っている途中の状態を使いながら計算する。
type Reached state = StateT (IntMap state)


{- | そのコミットまでの状態。合わせられなかった統合・解決と、その先にはない。

合わせた状態は、この計算の間だけ覚える。覚えないと、交差して重なった統合では、手間が段数に対して倍々に増える。
-}
stateAt
    :: (Monad m, Ord permission)
    => Source permission commit state violation m
    -> Verdicts permission violation
    -> Number
    -> Reached state m (Maybe state)
stateAt from known n = gets (IntMap.lookup n) >>= maybe computed (pure . Just)
    where
        computed = case lineageAt (source from) n of
            Just (Root _ _) -> Just <$> passed (start (sourceRule from))
            Just (Events {})
                | [p] <- parentNumbers (source from) n -> stateAt from known p >>= traverse passed
            Just commit
                | any isAdopted (IntMap.lookup n (verdicts known))
                , Just parents <- nonEmpty (parentNumbers (source from) n) ->
                    joinedAt from known (extra commit) parents
                        >>= either (const (pure Nothing)) (\s -> Just s <$ modify' (IntMap.insert n s))
            _ -> pure Nothing
        passed s = either (const s) id <$> stepOver from known s n
        extra = \case
            Resolution {} -> dropsAt (source from) n
            _ -> IntSet.empty


-- | 採用されたコミットのイベントだけを当てる。
stepOver
    :: (Monad m, Ord permission)
    => Source permission commit state violation m
    -> Verdicts permission violation
    -> state
    -> Number
    -> Reached state m (Either violation state)
stepOver from known s n = case (IntMap.lookup n (verdicts known), idOf (source from) n) of
    (Just Adopted, Just i) | any hasEvents (lineageAt (source from) n) -> do
        commit <- lift (fetch from i)
        let
            !at = standpointOf from known n i
        pure (step (sourceRule from) at commit s)
    _ -> pure (Right s)
    where
        hasEvents = \case
            Root _ _ -> True
            Events {} -> True
            Merge _ -> False
            Resolution {} -> False


{- | 規則に渡す、書いた時点の様子。

利用側の状態に、計算しないまま残ることがある。履歴と権限だけを取り出し、本文の読み手（'fetch'）は抱えない。抱えると、それを
通じて、加える前の記録の全体が残る。
-}
standpointOf
    :: Ord permission
    => Source permission commit state violation m
    -> Verdicts permission violation
    -> Number
    -> CommitId
    -> Standpoint permission
standpointOf Source {source = !h, standings = !standing} !known !n !i =
    Standpoint {
        self = i
        , knows = \other -> any (\o -> o /= n && isWithin h o n) (numberOf h other)
        , authority =
            foundedOn
                (isSoundIn h standing known)
                (foldMap (authorityAt standing) (parentNumbers h n))
        }


joinedAt
    :: (Monad m, Ord permission)
    => Source permission commit state violation m
    -> Verdicts permission violation
    -> IntSet
    -> NonEmpty Number
    -> Reached state m (Either (Clash violation) state)
joinedAt from known = joinHeads joining (start (sourceRule from))
    where
        joining =
            Joining {
                joiningHistory = source from
                , resolutionsAt = \n -> IntMap.findWithDefault IntSet.empty n (resolved known)
                , stateAfter = fmap (fromMaybe (start (sourceRule from))) . stateAt from known
                , adoptedAt = \n -> any isAdopted (IntMap.lookup n (verdicts known))
                , rivals = contests from
                , applying = stepOver from known
                }
