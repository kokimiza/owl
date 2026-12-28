{- | 第 1 層：権限（設計書 3.4）。

コミットごとに、その祖先だけから権限の状態を作る。祖先は後から増えないので、一度決まった結果は変わらない。規則が断ったコミットの
登録は、断ったと分かったところで 'mute' で無いものにする（FR-EYR-146）。
-}
module Eyrie.Judge.Authority
    ( Authority
    , isActive
    , holds
    , isForOneUse
    , enrolmentOf
    , everyEnrolment
    , activePrincipals
    , lingeringPrincipals
    , isFounded
    , foundedOn
    , introducers
    , keyHolders
    , recipientIn
    , MayControl
    , Powers (..)
    , Endorsing (..)
    , Refusal (..)
    , Standing
    , noStanding
    , extendStanding
    , refusals
    , authorityAt
    , effectiveControls
    , uses
    , muted
    , given
    , weighty
    , mute
    , rivalUses
    )
where

import Data.Foldable (toList)
import Data.IntMap.Strict (IntMap)
import Data.IntSet (IntSet)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Map.Strict (Map)
import Data.Set (Set)

import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie.Commit
import Eyrie.History


-- | 有効な支配イベントの集合。合わせるのは集合の和なので、順にも重なりにもよらない。
data Authority permission = Authority {
    enrolled :: !(Map Principal (Enrolment permission))
    , introducers :: !(Map Principal Principal)
    -- ^ 登録ごとの、それを書いた著者。失効した登録も含む（FR-EYR-147）
    , revoked :: !(Set Principal)
    , withdrawn :: !(Map Principal (Set permission))
    , forOneUse :: !(Set Principal)
    -- ^ 登録のうち、一度だけ使えるもの
    , spent :: !(Set Principal)
    , keyHolders :: !(Map KeyName (Set Principal))
    -- ^ 鍵を渡した者と、渡された者
    , baseless :: !(Set Principal)
    -- ^ 登録したコミットが採用されていない主体。第 1 層では、まだ分からないので空である
    }
    deriving stock (Eq, Show)


instance Ord permission => Semigroup (Authority permission) where
    a <> b =
        Authority
            (Map.union (enrolled a) (enrolled b))
            (Map.union (introducers a) (introducers b))
            (Set.union (revoked a) (revoked b))
            (Map.unionWith Set.union (withdrawn a) (withdrawn b))
            (Set.union (forOneUse a) (forOneUse b))
            (Set.union (spent a) (spent b))
            (Map.unionWith Set.union (keyHolders a) (keyHolders b))
            (Set.union (baseless a) (baseless b))


instance Ord permission => Monoid (Authority permission) where
    mempty = Authority Map.empty Map.empty Set.empty Map.empty Set.empty Set.empty Map.empty Set.empty


enrolmentOf :: Principal -> Authority permission -> Maybe (Enrolment permission)
enrolmentOf p = Map.lookup p . enrolled


-- | 登録があり、失効も、使い切りもしていない。採否の後に渡すものでは、登録したコミットが採用されてもいる（FR-EYR-144）。
isActive :: Principal -> Authority permission -> Bool
isActive p authority =
    Map.member p (enrolled authority)
        && Set.notMember p (revoked authority)
        && Set.notMember p (spent authority)
        && isFounded p authority


-- | 一度だけ使える主体か。使い切ったものも含む。
isForOneUse :: Principal -> Authority permission -> Bool
isForOneUse p = Set.member p . forOneUse


-- | 登録があり、失効しておらず、その権限を与えられていて、取り上げられていない。
holds :: Ord permission => Principal -> permission -> Authority permission -> Bool
holds p permission authority =
    isActive p authority
        && any (Set.member permission . grants) (enrolmentOf p authority)
        && not (any (Set.member permission) (Map.lookup p (withdrawn authority)))


-- | これまでのすべての登録。失効したものを含む。
everyEnrolment :: Authority permission -> Map Principal (Enrolment permission)
everyEnrolment = enrolled


-- | 有効な主体と、いま持っている権限。取り上げられたものは除く。
activePrincipals :: Ord permission => Authority permission -> Map Principal (Set permission)
activePrincipals authority =
    Map.withoutKeys (standingPrincipals authority) (baseless authority)


{- | 登録したコミットが採用されていないのに、止められていない主体と、その権限。書くことも鍵を受け取ることもできないが、
その失効だけは効くので、見つけて止められるように分けて返す。
-}
lingeringPrincipals :: Ord permission => Authority permission -> Map Principal (Set permission)
lingeringPrincipals authority = Map.restrictKeys (standingPrincipals authority) (baseless authority)


standingPrincipals :: Ord permission => Authority permission -> Map Principal (Set permission)
standingPrincipals authority =
    Map.mapWithKey
        remaining
        (Map.withoutKeys (enrolled authority) (Set.union (revoked authority) (spent authority)))
    where
        remaining p e = Set.difference (grants e) (Map.findWithDefault Set.empty p (withdrawn authority))


-- | 登録したコミットが採用されていないと分かっている主体では、ない。
isFounded :: Principal -> Authority permission -> Bool
isFounded p = Set.notMember p . baseless


-- | 採否が決まった後の権限の状態にする。登録が採用された主体を見分ける関数を渡す。
foundedOn :: (Principal -> Bool) -> Authority permission -> Authority permission
foundedOn isSound authority = authority {baseless = Set.filter (not . isSound) (Map.keysSet (enrolled authority))}


-- | 誰が誰を登録・失効・縮小してよいか。渡すのは、祖先の権限の状態と、コミットの署名の欄だけ。
type MayControl permission = Authority permission -> Signed permission -> Control permission -> Bool


-- | 利用側が決める、権限の使い方。どれも、状態を見ずに決める（FR-EYR-113）。
data Powers permission = Powers {
    mayControl :: MayControl permission
    , mayResolve :: Authority permission -> Signed permission -> Bool
    -- ^ 分岐を解決してよいか。解決にはイベントがないので、規則では確かめられない
    , endorsing :: Authority permission -> Signed permission -> Endorsing
    -- ^ このコミットは、祖先の何を裏書きするか
    , isWeighty :: Control permission -> Bool
    -- ^ この支配イベントを含むコミットには、@ForEnrolments@ の裏書きだけを数えるか
    }


-- | 裏書きの重さ。後のものほど重い。
data Endorsing
    = NoWord
    | ForRecords
    | -- | 登録を含むコミットも裏書きする。記録を積んだだけで、気付かずに登録を認めることを防ぐ（FR-EYR-116）
      ForEnrolments
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 書いた時点で、書いてよくなかった理由。
data Refusal permission
    = NotActive Principal
    | Lacks Principal (Set permission)
    | -- | 規則が断ったコミットが登録した主体に頼っている（FR-EYR-146）
      EnrolledByRefused Principal
    | -- | 署名の要る主体の権限を、その署名なしに使っている（FR-EYR-142）
      Unproven Principal
    | -- | 登録するコミットにも署名の要る主体が、署名していない（FR-EYR-143）。イベントの番号
      Unshown Int
    | -- | イベントの番号
      ControlRefused Int
    | -- | 解決する権限がない
      ResolutionRefused
    | -- | 一度だけ使える主体と一緒に、ほかの主体に頼っている
      NotAlone Principal
    | -- | 一度だけ使える主体の後継を、ちょうど一つ登録していない
      NeedsSuccessor Principal
    | -- | この主体の使用として、別のコミットを選んである
      NotChosen Principal CommitId
    deriving stock (Eq, Show)


data Standing permission = Standing {
    authorities :: !(IntMap (Authority permission))
    , refusals :: !(IntMap (NonEmpty (Refusal permission)))
    , effectiveControls :: !(IntMap (Map Int (Control permission)))
    -- ^ 有効な支配イベント。境界の外になっても効き続ける
    , uses :: !(Map Principal IntSet)
    -- ^ 一度だけ使える主体を、使ったコミット
    , muted :: !(Set Principal)
    -- ^ 規則が断ったコミットが登録した主体。何もできない
    , given :: !(IntMap Endorsing)
    -- ^ コミットごとの、裏書きの重さ。裏書きにならないものは、ない
    , weighty :: !IntSet
    -- ^ 重い裏書きの要るコミット
    }


noStanding :: Standing permission
noStanding = Standing IntMap.empty IntMap.empty IntMap.empty Map.empty Set.empty IntMap.empty IntSet.empty


{- | そのコミットの登録を、無いものにする。子を加える前に呼ぶこと。失効・縮小と、鍵を渡した記録と、使い切りは残す。

登録した主体は、何かに頼られても、失効や裏書きの力を持たない。有無を数える判断にも入らない。
-}
mute :: History permission -> Number -> Standing permission -> Standing permission
mute history n standing
    | Set.null newcomers = standing
    | otherwise =
        standing {
            authorities =
                IntMap.adjust (\a -> a {baseless = Set.union newcomers (baseless a)}) n (authorities standing)
            , muted = Set.union newcomers (muted standing)
            }
    where
        newcomers =
            Set.fromList
                [ Principal i at
                | Just i <- [idOf history n]
                , (at, control) <- foldMap Map.toList (IntMap.lookup n (effectiveControls standing))
                , enrols control
                ]
        enrols = \case
            Enrol _ -> True
            EnrolForOneUse _ -> True
            _ -> False


-- | 二度以上使われた主体と、その使用。使ったことを知る者は使えないので、どの二つも並行している。
rivalUses :: Standing permission -> Map Principal IntSet
rivalUses = Map.filter ((> 1) . IntSet.size) . uses


-- | そのコミットまでの権限の状態。
authorityAt :: Ord permission => Standing permission -> Number -> Authority permission
authorityAt standing n = IntMap.findWithDefault mempty n (authorities standing)


-- | コミットを一つ加える。番号の順に、一つずつ加えること。
extendStanding
    :: Ord permission
    => Powers permission
    -> Map Principal CommitId
    -> History permission
    -> Standing permission
    -> Number
    -> Standing permission
extendStanding powers chosen history = admit
    where
        admit s n = case (,) <$> idOf history n <*> lineageAt history n of
            Nothing -> s
            Just (i, commit) ->
                let
                    before = case parentNumbers history n of
                        [] -> mempty
                        p : ps -> foldl' (\a q -> merged a (authorityAt s q)) (authorityAt s p) ps
                    controls = controlsOf commit
                    spending = usedBy before commit
                    after =
                        foldl'
                            (<>)
                            before
                            ( mempty {spent = spending}
                                : [effectOf i (author <$> signedBy commit) at control | (at, control) <- Map.toList controls]
                            )
                in
                    case nonEmpty (refusalsOf i before commit) of
                        Just reasons ->
                            s {
                                authorities = IntMap.insert n before (authorities s)
                                , refusals = IntMap.insert n reasons (refusals s)
                                }
                        Nothing
                            | Map.null controls -> spoken {authorities = IntMap.insert n before (authorities s)}
                            | otherwise ->
                                spoken {
                                    authorities = IntMap.insert n after (authorities s)
                                    , effectiveControls = IntMap.insert n controls (effectiveControls s)
                                    , uses =
                                        Map.unionWith IntSet.union (uses s) (Map.fromSet (const (IntSet.singleton n)) spending)
                                    , weighty = if any (isWeighty powers) controls then IntSet.insert n (weighty s) else weighty s
                                    }
                            where
                                spoken = case endorsing powers before <$> signedBy commit of
                                    Just word | word /= NoWord -> s {given = IntMap.insert n word (given s)}
                                    _ -> s
        -- 違いがなければ元の値を使い回す
        merged a b = if a == b then a else a <> b
        usedBy before commit =
            Set.filter (`isForOneUse` before) (foldMap (Map.keysSet . reliance) (signedBy commit))
        refusalsOf i before = \case
            Root _ _ -> []
            commit ->
                foldMap (refused i before commit) (toList (signedBy commit))
                    <> [ResolutionRefused | Resolution _ _ signed <- [commit], not (mayResolve powers before signed)]
        refused i before commit signed =
            foldMap (uncurry (lacking before)) (Map.toList (reliance signed))
                <> [ Unproven p
                   | (p, needed) <- Map.toList (Map.withoutKeys (reliance signed) (signersOf signed))
                   , not (Set.null needed)
                   , any ((/= NoProof) . proof) (enrolmentOf p before)
                   ]
                <> foldMap (misused i commit signed) (Set.toList (usedBy before commit))
                <> [ Unshown at
                   | (at, Enrol enrolment) <- Map.toList (controlsOf commit)
                   , proof enrolment == ItsSignatureThroughout
                   , Set.notMember (Principal i at) (cosigners signed)
                   ]
                <> [ ControlRefused at
                   | (at, control) <- Map.toList (controlsOf commit)
                   , not (known i before commit signed control && mayControl powers before signed control)
                   ]
        -- 頼る相手を一つに限るのは、一緒に頼った主体の失効が、後継まで及ばないようにするため
        misused i commit signed p =
            [NotAlone p | Map.size (reliance signed) > 1]
                <> [NeedsSuccessor p | length [() | EnrolForOneUse _ <- Map.elems (controlsOf commit)] /= 1]
                <> [NotChosen p other | Just other <- [Map.lookup p chosen], other /= i]
        lacking before p needed
            | not (isFounded p before) = [EnrolledByRefused p]
            | not (isActive p before) = [NotActive p]
            | Set.null missing = []
            | otherwise = [Lacks p missing]
            where
                missing = Set.filter (\permission -> not (holds p permission before)) needed
        known i before commit signed = \case
            Enrol enrolment ->
                all (\p -> isOrdinary p && all (`asStrongAs` enrolment) (enrolmentOf p before)) (succeeds enrolment)
            EnrolForOneUse _ -> isForOneUse (author signed) before
            Revoke p -> isOrdinary p
            Withdraw p _ -> isOrdinary p
            Entrust key recipients ->
                all
                    (`Map.member` enrolled (before <> foldMap enrolling (Map.toList (controlsOf commit))))
                    (recipientIn i `Set.map` recipients)
                    && all (Set.member (author signed)) (Map.lookup key (keyHolders before))
            where
                -- 一度だけ使える主体は、使うほかに終わらせる方法がない。盗まれた端末に止められると、復旧できなくなる
                isOrdinary p = Map.member p (enrolled before) && not (isForOneUse p before)
                -- 引き継いで、確かめ方を弱くすることはできない
                asStrongAs old new = proof old <= proof new
                enrolling (at, c) = case c of
                    Enrol _ -> effectOf i Nothing at c
                    EnrolForOneUse _ -> effectOf i Nothing at c
                    _ -> mempty


effectOf
    :: Ord permission => CommitId -> Maybe Principal -> Int -> Control permission -> Authority permission
effectOf i giver at = \case
    Enrol enrolment -> introduced enrolment
    EnrolForOneUse permissions ->
        (introduced (Enrolment permissions Nothing ItsSignature)) {forOneUse = Set.singleton self}
    Revoke p -> mempty {revoked = Set.singleton p}
    Withdraw p permissions -> mempty {withdrawn = Map.singleton p permissions}
    Entrust key recipients ->
        mempty {
            keyHolders =
                Map.singleton key (Set.union (foldMap Set.singleton giver) (Set.map (recipientIn i) recipients))
            }
    where
        self = Principal i at
        introduced enrolment =
            mempty {
                enrolled = Map.singleton self enrolment
                , introducers = foldMap (Map.singleton self) giver
                }


-- | 渡した相手を、登録の位置に直す。
recipientIn :: CommitId -> Enrollee -> Principal
recipientIn i = \case
    Enrolled p -> p
    EnrolledHere at -> Principal i at
