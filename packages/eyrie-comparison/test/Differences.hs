{- | OWL と eyrie の採否の違いと、その説明。

説明は、eyrie の規則（設計書 3 章）が OWL の今の規則と違う点の一つずつに当たる。どの説明にも当たらない違いは、どちらかの誤りである。
-}
module Differences
    ( Verdict (..)
    , Reason (..)
    , SideBySide (..)
    , compared
    , roots
    , reasons
    , unvouched
    , unvouchedInOwl
    , mutualTakings
    , takingOnlyDeed
    , owlTakes
    , eyrieTakes
    )
where

import Data.Foldable (toList)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, isJust)
import Data.Set (Set)
import Domain.Actor.RecordedEvents (ActorRefusal (..))
import Domain.Actor.Registry (ActorError (..), ApprovalPolicy (..))
import Domain.Book.Admission (Admission)
import Domain.Membership (MemberRole)
import Eyrie hiding (ancestorsOf)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Domain.Membership qualified as Device

import Books
import Lineages
import Story
import Telling


-- | 一つの操作の、二つの判定。eyrie の判定がないものは、祖先で登録されていない主体に頼るなどで、履歴に入る前に断られている。
data Verdict = Verdict {
    byOwl :: Maybe (Either AdmissionRefusal Admission)
    , byEyrie :: Maybe (Judgement Right' ())
    }
    deriving stock Show


data SideBySide = SideBySide {
    told :: Told
    , known :: Map Int (Set Int)
    , verdictOf :: Map Int Verdict
    }


compared :: Story -> SideBySide
compared ds =
    SideBySide
        together
        (ancestry ds)
        (Map.fromList [(n, Verdict (Map.lookup n owl) (Map.lookup n eyrie)) | n <- map number ds])
    where
        together = tell ds
        owl = verdicts (books together)
        eyrie = adoptedBy together


owlTakes, eyrieTakes :: Verdict -> Bool
owlTakes = any (either (const False) (const True)) . byOwl
eyrieTakes = any isAdopted . byEyrie


-- | 判定の違う操作のうち、祖先には違いのないもの。
roots :: SideBySide -> [Deed]
roots c = [d | d <- story (told c), differs (number d), not (any differs (before (known c) d))]
    where
        differs n = any (\v -> owlTakes v /= eyrieTakes v) (Map.lookup n (verdictOf c))


-- | 二つの規則の違い。
data Reason
    = -- | 境界の外の失効・縮小。OWL は記録ごと受け入れ、eyrie は効果だけを残す
      OnlyTheEffectStays
    | -- | OWL が受け入れなかった失効。書いた時点で権限があれば、eyrie では効く
      ARefusedRevocationCounts
    | -- | OWL だけが数える失効。eyrie では書いた時点の権限がなく無効なものや、ほかの系列から見れば引き上げである役割の変更
      OwlAloneHeedsTheRevocation
    | -- | 失効した端末が、失効の外で登録した主体に頼る。登録に裏書きがあっても、eyrie は信頼しない
      ReliesOnADoubtedEnrolment
    | -- | 停止された利用者・パスキーでサインインを始める記録。OWL は記録の主体だけを、eyrie は使ったパスキーも見る
      SignsInWithAStoppedKey
    | -- | 役割を下げられた利用者が、並行して承認した記録。OWL の境界は利用者の役割を見ず、eyrie は見る
      ApprovedByOneWhoWasLowered
    | -- | 承認を必須にする変更と並行した、承認のない管理。OWL は受け入れ、eyrie は裏書きされるまで受け入れない
      ManagesWithoutTheNewApproval
    | -- | 同じ端末・利用者の登録が並行して二つある。OWL は名前で、eyrie は登録の位置で見分ける
      EnrolledTwice
    | -- | 解決で外した系列の登録・失効。OWL では消え、eyrie では残る
      ADroppedControlStands
    | -- | 親が受け入れられない。OWL は子をすべて断り、eyrie は子を別に判断する
      TheParentIsRefused
    | -- | すでに停止したパスキーの停止、終わったセッションの終了。OWL の登録簿が断る。eyrie では第 3 層の仕事で、ここでは比べていない
      RevokesWhatIsRevoked
    | -- | OWL が、失効より先に受け入れた記録。OWL は受け入れたものを戻さず、eyrie は届いた順によらない
      AdmittedBeforeTheRevocation
    | -- | 同じ端末・利用者の役割を、並行して変えた。OWL は統合の順で後のものを採り、eyrie は取り上げた方を採る
      RolesChangedBeside
    | -- | 裏書きする記録も、それを知らずに止められた利用者・パスキーに頼る。OWL は書いた端末だけを見て数え、eyrie は数えない
      TheWitnessReliesOnOneStopped
    | -- | サインアウトと並行して、同じセッションで書いた記録。OWL は受け入れ、eyrie は終わったセッションとして扱う
      UsesASessionThatEnded
    | -- | 並行する復旧。OWL は互いに失効させ、eyrie は祖先にある端末だけを失効させる
      RecoveredBeside
    | -- | 承認が任意の間に、Owner でない端末が、承認なしに利用者の登録簿を変える。並行して役割を下げられた端末も同じ。OWL は端末の役割を見ず、eyrie は見る
      ManagesPeopleFromALowerDevice
    | -- | 承認が任意の間に、復旧コードで、Owner でない利用者の一つ目のパスキーを足す。登録には復旧コードかパスキーが要る代わりに、復旧コードで足せる。OWL の復旧で作り直せるのは Owner のパスキーだけ
      TheCodeEnrolsAFirstKey
    | -- | 承認も許しもないか、並行して役割を下げられた端末の解決。裏書きになるはずの記録が、その解決だったときも同じ。OWL は管理の権限を見ず、eyrie は見る
      ResolvesWithoutAuthority
    | -- | 失効の外の登録を、Owner の承認も復旧の鍵もない記録が裏書きしている。OWL は数え、eyrie は数えない
      EnrolmentNeedsAnOwner
    | -- | 裏書きする記録を書いた端末が、それを知らずに役割を下げられている。OWL は数え、eyrie は数えない
      TheWitnessWasLowered
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | この違いに当てはまる説明。
reasons :: SideBySide -> Deed -> [Reason]
reasons c d = case Map.lookup n (verdictOf c) of
    Nothing -> []
    Just v
        | owlTakes v -> [r | (r, True) <- stricter (byEyrie v)]
        | otherwise -> [r | (r, True) <- looser (byOwl v)]
    where
        n = number d
        prints = Map.map (\(Footprint _ shape) -> shape) (footprints (lineages (told c)))
        ancestorsOf m = Map.findWithDefault Set.empty m (known c)
        descendants = [m | (m, xs) <- Map.toList (known c), Set.member n xs]
        controlsIn m = maybe [] (toList . controlsOf) (Map.lookup m prints)
        enrols = \case
            Enrol _ -> True
            _ -> False
        -- この記録か、裏書きになりうる子孫から見て、外されたもの
        dropped =
            Set.fromList
                [ numberOf x
                | m <- Set.toList (foldMap ancestorsOf descendants)
                , Just (Resolution _ xs _) <- [Map.lookup m prints]
                , x <- Set.toList xs
                ]
        aDroppedControlStands = any (not . null . controlsIn) dropped
        enrolledTwice = or [length [() | e <- story (told c), who `elem` enrolledBy (act e)] > 1 | who <- involved]

        stricter judgement =
            [ (OnlyTheEffectStays, isJust causes && not (null (controlsIn n)) && not (any enrols (controlsIn n)))
            , (AdmittedBeforeTheRevocation, any (any isLater) causes)
            , (RolesChangedBeside, rolesChangedBeside)
            , (TheWitnessReliesOnOneStopped, any (stopsAWitness . number) (story (told c)))
            , (ARefusedRevocationCounts, isJust causes && any (\m -> refusedByOwl m && isLawful c m) lowering)
            ,
                ( ReliesOnADoubtedEnrolment
                , any (\cs -> any (reliesOnOneOutside cs) descendants) causes || aWitnessIsDoubted
                )
            , (UsesASessionThatEnded, any (any (does isSignOut)) causes)
            , (SignsInWithAStoppedKey, isJust causes && isSignIn (act d))
            , (ManagesWithoutTheNewApproval, any (any (does (== SetPolicy ApprovalRequired))) causes)
            , (ApprovedByOneWhoWasLowered, any (any (does lowersAPerson)) causes)
            ,
                ( ManagesPeopleFromALowerDevice
                , changesPeople (act d) && (isRefusedControl judgement || isJust causes) || aWitnessIsLower
                )
            ,
                ( ResolvesWithoutAuthority
                , any lacksResolving (d : witnesses)
                )
            , (EnrolmentNeedsAnOwner, isJust causes && any addsSomeone (controlsIn n) && not (null witnesses))
            , (TheWitnessWasLowered, isJust causes && any (\m -> any (isLoweredIn m) witnesses) (story (told c)))
            , (EnrolledTwice, isJust causes && enrolledTwice)
            , (ADroppedControlStands, aDroppedControlStands)
            ]
            where
                causes = boundaryOf judgement
        isRefusedControl = \case
            Just (Unauthorised reasons') -> or [True | ControlRefused _ <- toList reasons']
            _ -> False
        isRefusedResolution = \case
            Just (Unauthorised reasons') -> ResolutionRefused `elem` reasons'
            _ -> False
        -- 解決の権限が足りないか、並行して役割を下げられている
        lacksResolving e = isRefusedResolution (judgedAs e) || isKeep && any (any lowersIt) (boundaryOf (judgedAs e))
            where
                isKeep = case act e of
                    Keep _ -> True
                    _ -> False
                lowersIt = does \case
                    ChangeRole who _ -> who == by e
                    _ -> False
        judgedAs e = byEyrie =<< Map.lookup (number e) (verdictOf c)
        witnesses = [e | e <- following, by e /= by d]
        -- サインインのほかの登録
        addsSomeone = \case
            Enrol e -> null [() | SessionOf {} <- Set.toList (grants e)]
            EnrolForOneUse _ -> True
            _ -> False
        isLoweredIn m e = case act m of
            ChangeRole who _ -> who == by e && Set.notMember (number e) (ancestorsOf (number m))
            _ -> False
        boundaryOf = \case
            Just (BeyondBoundary xs) -> Just (map numberOf (toList xs))
            _ -> Nothing
        -- この記録か、裏書きになりうる子孫の、書いた端末・利用者・パスキーを止める記録
        lowering =
            [ number e
            | e <- story (told c)
            , any (`lowers` act e) involved
            ]
        isRepeated = \case
            AlreadyRevoked _ -> True
            _ -> False
        following = [e | e <- story (told c), number e `elem` descendants]
        -- 別の端末の子孫が、止められた利用者・パスキーに頼っている
        stopsAWitness m =
            or
                [ does (lowers who) m
                | e <- following
                , by e /= by d
                , who <- subjectsOf e
                , who /= TheDevice (by e)
                , m /= number e
                , Set.notMember (number e) (ancestorsOf m)
                ]
        -- 別の端末の子孫そのものが、疑わしい登録に頼っていて、裏書きにならない
        aWitnessIsDoubted =
            or
                [ reliesOnOneOutside cs (number e)
                | e <- following
                , by e /= by d
                , Just cs <- [boundaryOf . byEyrie =<< Map.lookup (number e) (verdictOf c)]
                ]
        -- 裏書きになるはずの記録が、端末の役割が足りずに断られている
        aWitnessIsLower =
            or
                [ isRefusedControl (byEyrie =<< Map.lookup (number e) (verdictOf c))
                | e <- following
                , by e /= by d
                , changesPeople (act e)
                ]
        isLater m = fromMaybe False ((>) <$> Map.lookup m rounds <*> Map.lookup n rounds)
        rounds = admittedInRound (books (told c))
        rolesChangedBeside =
            or
                [ setsRoleOf who (act e) && setsRoleOf who (act e')
                | who <- involved
                , e <- story (told c)
                , e' <- story (told c)
                , number e < number e'
                , Set.notMember (number e) (ancestorsOf (number e'))
                ]
        does what m = or [what (act e) | e <- story (told c), number e == m]
        refusedByOwl m = maybe True (not . owlTakes) (Map.lookup m (verdictOf c))
        -- 失効のどれかの祖先にない登録に頼る
        reliesOnOneOutside cs m =
            or
                [ Set.notMember (numberOf at) (ancestorsOf cause)
                | Just signed <- [signedBy =<< Map.lookup m prints]
                , Principal at _ <- Map.keys (relies signed)
                , cause <- cs
                ]

        looser = \case
            Just (Left ParentNotAdmitted) -> [(TheParentIsRefused, True)]
            Just (Left BeyondRevocation) ->
                [
                    ( OwlAloneHeedsTheRevocation
                    , any (\m -> not (isLawful c m) || all enrols (controlsIn m)) lowering
                    )
                , (RecoveredBeside, any besideARecovery (n : descendants))
                , (TheCodeEnrolsAFirstKey, any (enrolsAFirstKeyByCode . number) following)
                , (EnrolledTwice, enrolledTwice)
                , (ADroppedControlStands, aDroppedControlStands)
                ]
            Just (Left (AuthorRefused _)) -> asOfItsAncestors
            Just (Left (ActorRefused (ActorRejected es))) | all isRepeated es -> [(RevokesWhatIsRevoked, True)]
            Just (Left (ActorRefused (ActorRejected [RecoveryNotAuthorized])))
                | Recover _ (Just _) <- act d -> (TheCodeEnrolsAFirstKey, True) : asOfItsAncestors
            Just (Left (ActorRefused InvalidSession)) | endsAnEndedSession -> [(RevokesWhatIsRevoked, True)]
            Just (Left (ActorRefused _)) -> asOfItsAncestors
            _ -> []
        -- 裏書きになるはずの復旧が、祖先だけで判断しても、足すパスキーを理由に断られる。裏書きを失った記録の側に、違いが出る
        enrolsAFirstKeyByCode m =
            Map.lookup m (verdictsWithin (books (told c)) m)
                == Just (Left (ActorRefused (ActorRejected [RecoveryNotAuthorized])))
        asOfItsAncestors =
            [ (ADroppedControlStands, aDroppedControlStands)
            , (RolesChangedBeside, rolesChangedBeside)
            ]
        endsAnEndedSession = case act d of
            SignOut _ -> or [act e == act d | e <- story (told c), Set.member (number e) (ancestorsOf n)]
            _ -> False
        involved =
            Set.toList (Set.fromList (concat [subjectsOf e | e <- story (told c), number e `elem` descendants]))
        besideARecovery m =
            or
                [ Set.notMember m (ancestorsOf (number r)) && Set.notMember (number r) (ancestorsOf m)
                | r <- story (told c)
                , Recover _ _ <- [act r]
                ]


-- | 祖先の時点で、書いてよかったか。境界の外でも、失効の効果は残る。
isLawful :: SideBySide -> Int -> Bool
isLawful c n = case byEyrie =<< Map.lookup n (verdictOf c) of
    Just (Unauthorised _) -> False
    Nothing -> False
    _ -> True


-- | その相手を止めるか、権限を取り上げるか。
lowers :: Party -> Act -> Bool
lowers who = \case
    ChangeRole m _ -> TheDevice m == who
    Retire p -> ThePerson p == who
    ChangePersonRole p _ -> ThePerson p == who
    RevokeKey _ k -> TheKey k == who
    Recover _ (Just (p, _)) | ThePerson p == who -> True
    a -> case who of
        TheDevice m -> stops m a
        _ -> False


-- | その端末を失効させるか。
stops :: Device -> Act -> Bool
stops who = \case
    RevokeDevice m -> m == who
    Recover m _ -> m /= who
    _ -> False


setsRoleOf :: Party -> Act -> Bool
setsRoleOf who = \case
    ChangeRole m _ -> TheDevice m == who
    ChangePersonRole p _ -> ThePerson p == who
    a -> who `elem` enrolledBy a


isSignOut :: Act -> Bool
isSignOut = \case
    SignOut _ -> True
    _ -> False


lowersAPerson :: Act -> Bool
lowersAPerson = \case
    ChangePersonRole _ _ -> True
    _ -> False


isSignIn :: Act -> Bool
isSignIn = \case
    SignIn {} -> True
    _ -> False


data Party = TheDevice Device | ThePerson Person | TheKey Key
    deriving stock (Eq, Ord, Show)


-- | 記録が頼る相手。
subjectsOf :: Deed -> [Party]
subjectsOf d =
    TheDevice (by d)
        : claimed <> case act d of
            SignIn p k _ -> [ThePerson p, TheKey k]
            _ -> []
    where
        claimed = case claim d of
            Nameless -> []
            Named p -> [ThePerson p]
            InSession p _ -> [ThePerson p]
            ApprovedWith p k -> [ThePerson p, TheKey k]


enrolledBy :: Act -> [Party]
enrolledBy = \case
    Found -> [TheDevice 0]
    AddDevice m _ -> [TheDevice m]
    Recover m _ -> [TheDevice m]
    Register p _ -> [ThePerson p]
    _ -> []


-- | OWL がその失効を、その記録より後に受け入れたのではない。OWL は、受け入れたものを戻さない。
heededByOwl :: SideBySide -> (Deed, Deed) -> Bool
heededByOwl c = \(d, r) -> fromMaybe False ((<=) <$> Map.lookup (number r) rounds <*> Map.lookup (number d) rounds)
    where
        rounds = admittedInRound (books (told c))


{- | 失効した端末が失効を知らずに書き、ほかのどの端末もその上に書いていないもの。どちらの規則も受け入れてはならない。

操作の列だけから求める。端末を登録した記録が失効の祖先になければ、その失効は別の登録に向いたものなので数えない。
失効のコミットそのものは、その失効の祖先にあるものとして扱う。
-}
unvouched :: SideBySide -> [(Deed, Deed)]
unvouched c = unvouchedWhere (isLawful c) (isLawful c) c


{- | 同じものを、OWL の判定で求める。失効は受け入れたものだけを、裏書きは、境界の外で受け入れなかったものも数える。
境界の外でも、書いた端末がその祖先を受け取っていたことは分かる。
-}
unvouchedInOwl :: SideBySide -> [(Deed, Deed)]
unvouchedInOwl c = filter (heededByOwl c) (unvouchedWhere takes (\n -> takes n || isBeyond n) c)
    where
        takes n = any owlTakes (Map.lookup n (verdictOf c))
        isBeyond n =
            (byOwl =<< Map.lookup n (verdictOf c))
                `elem` [Just (Left BeyondRevocation), Just (Left ParentNotAdmitted)]


unvouchedWhere :: (Int -> Bool) -> (Int -> Bool) -> SideBySide -> [(Deed, Deed)]
unvouchedWhere isRevocation isWord c =
    [ (d, r)
    | d <- ds
    , not (isUnited (books (told c)) (number d))
    , not (isRecovery d)
    , r <- ds
    , number r /= number d
    , stops (by d) (act r)
    , isRevocation (number r)
    , Set.notMember (number r) (ancestorsOf (number d))
    , Set.notMember (number d) (ancestorsOf (number r))
    , all (\e -> Set.member (number e) (ancestorsOf (number r))) (enrolmentsBefore d)
    , not (any (isWitness d r) ds)
    ]
    where
        ds = story (told c)
        ancestorsOf m = Map.findWithDefault Set.empty m (known c)
        isRecovery e = case act e of
            Recover _ _ -> True
            _ -> False
        enrolmentsBefore d =
            [ e | e <- ds, TheDevice (by d) `elem` enrolledBy (act e), Set.member (number e) (before (known c) d)
            ]
        -- 同じ端末でも、この失効が知らない別の登録で書いていれば、止められていない別の著者である
        holdsAnother d r e =
            any
                ( \x ->
                    Set.notMember (number x) (ancestorsOf (number r))
                        && Set.notMember (number x) (ancestorsOf (number d))
                )
                (enrolmentsBefore e)
        isWitness d r e =
            Set.member (number d) (before (known c) e)
                -- 復旧を書くのは端末ではなく、組織の復旧の鍵
                && (by e /= by d || isRecovery e || holdsAnother d r e)
                && not (isUnited (books (told c)) (number e))
                && isWord (number e)


{- | 取り上げるだけの操作か。失効と、祖先の役割より下げる役割変更だけを数える。
上げる変更と、同じ役割への変更は、取り上げではない。
-}
takingOnlyDeed :: SideBySide -> Deed -> Bool
takingOnlyDeed c d = maybe False (const True) (takingTarget c d)


-- | 取り上げる相手の端末。取り上げるだけの操作でなければ、ない。
takingTarget :: SideBySide -> Deed -> Maybe Device
takingTarget c d = case act d of
    RevokeDevice target -> Just target
    ChangeRole target role
        | Just held <- roleBefore c d target
        , rank role < rank held ->
            Just target
    _ -> Nothing
    where
        rank :: MemberRole -> Int
        rank = \case
            Device.Owner -> 2
            Device.Bookkeeper -> 1
            Device.Viewer -> 0


-- | 祖先で最後に決まった役割。並行する決め方が食い違えば、決まらないものとして扱う。
roleBefore :: SideBySide -> Deed -> Device -> Maybe MemberRole
roleBefore c d device = case maximal of
    [] -> Nothing
    e : es
        | all ((== roleOf e) . roleOf) es -> roleOf e
        | otherwise -> Nothing
    where
        settings =
            [ e
            | e <- story (told c)
            , Set.member (number e) (before (known c) d)
            , maybe False (const True) (roleOf e)
            ]
        maximal =
            [ e
            | e <- settings
            , not
                (any (\other -> number e /= number other && Set.member (number e) (before (known c) other)) settings)
            ]
        roleOf e = case act e of
            Found | device == 0 -> Just Device.Owner
            AddDevice added role | added == device -> Just role
            ChangeRole changed role | changed == device -> Just role
            Recover recovered _ | recovered == device -> Just Device.Owner
            _ -> Nothing


{- | 二つの記録が、並行して互いに取り上げ合うか（MB7）。

操作の種類だけでは決めない。互いの著者を相手に取り上げるだけの操作で、どちらも相手の祖先になく、
著者が別の端末で、両方の著者の登録が両方の記録の祖先にあるときに限る。
片側だけの失効、第三者への失効、上げる役割変更は、ここに入らない。
-}
mutualTakings :: SideBySide -> Deed -> Deed -> Bool
mutualTakings c d r =
    by d /= by r
        && number d `Set.notMember` before (known c) r
        && number r `Set.notMember` before (known c) d
        && takingTarget c d == Just (by r)
        && takingTarget c r == Just (by d)
        && enrolledBeforeBoth (by d)
        && enrolledBeforeBoth (by r)
    where
        -- 著者の登録のうち、どちらかの祖先で最後のものが、両方の記録の祖先にあること。
        -- 片方の系列で登録し直した著者は、もう片方から見れば別の登録なので、互いとはみなさない
        enrolledBeforeBoth device =
            not (null maximal)
                && all
                    (\e -> Set.member (number e) (before (known c) r) && Set.member (number e) (before (known c) d))
                    maximal
            where
                enrolments =
                    [ e
                    | e <- story (told c)
                    , TheDevice device `elem` enrolledBy (act e)
                    , Set.member (number e) (before (known c) d) || Set.member (number e) (before (known c) r)
                    ]
                maximal =
                    [ e
                    | e <- enrolments
                    , not
                        ( any
                            (\other -> number e /= number other && Set.member (number e) (before (known c) other))
                            enrolments
                        )
                    ]
