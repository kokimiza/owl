{- | 操作の列を eyrie のコミットに直す。OWL を載せ替えるときの、対応の下書きでもある。

主体は、端末・利用者・パスキー・サインインと、組織の復旧の鍵、そして「承認なしで管理してよい」という許しの六種類。許しを主体にすると、
承認を必須にすることが失効になり、並行していても、先に進んだ方ではなく厳しい方が勝つ。
-}
module Lineages
    ( Right' (..)
    , Lineages (..)
    , noLineages
    , commitDeed
    , liveBefore
    , labelOf
    , commitOf
    , numberOf
    , Evaluated
    )
where

import Data.Functor.Identity (runIdentity)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set (Set)
import Domain.Actor.Registry (ActorRole, ApprovalPolicy (..))
import Domain.Membership (MemberRole)
import Eyrie

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Domain.Actor.Registry qualified as Actor
import Domain.Membership qualified as Peer

import Story


-- | 主体の種類と、その主体ができること。
data Right'
    = IsDevice Device
    | Write
    | Manage
    | IsPerson Person
    | -- | 利用者の Owner：承認して管理できる
      Approve
    | KeyOf Person
    | SessionOf Person Device
    | -- | 組織の復旧の鍵
      Restore
    | -- | 承認なしの管理
      Unattended
    deriving stock (Eq, Ord, Show)


type Evaluated = Evaluation Right' () ()


data Subject = DeviceNo Device | PersonNo Person | KeyNo Key | SessionNo Session | RootKey | Waiver
    deriving stock (Eq, Ord, Show)


data Lineages = Lineages {
    judgedSoFar :: Maybe Evaluated
    , introduced :: [(Subject, Principal, Int)]
    -- ^ 新しい順
    , closures :: Map Int (Set Int)
    , footprints :: Map Int (Footprint Right')
    , openedWith :: Map Principal Principal
    -- ^ サインインごとの、使ったパスキー
    }


noLineages :: Lineages
noLineages = Lineages Nothing [] Map.empty Map.empty Map.empty


commitOf :: Int -> CommitId
commitOf n =
    fromMaybe
        (error "commit id")
        (commitId "sample/1" (BS.pack (fromIntegral (n * 37 `mod` 251) : fromIntegral n : replicate 30 0)))


numberOf :: CommitId -> Int
numberOf = maybe 0 (fromIntegral . fst) . BS.uncons . BS.drop 1 . commitIdBytes


deviceRights :: MemberRole -> Set Right'
deviceRights = \case
    Peer.Owner -> Set.fromList [Write, Manage]
    Peer.Bookkeeper -> Set.singleton Write
    Peer.Viewer -> Set.empty


personRights :: ActorRole -> Set Right'
personRights = \case
    Actor.Owner -> Set.singleton Approve
    Actor.Member -> Set.empty


-- | 端末・パスキー・復旧の鍵は、鍵を持つ。利用者・サインイン・許しは、持たない。
proofOf :: Subject -> Proof
proofOf = \case
    DeviceNo _ -> ItsSignature
    KeyNo _ -> ItsSignature
    RootKey -> ItsSignature
    PersonNo _ -> NoProof
    SessionNo _ -> NoProof
    Waiver -> NoProof


rules :: Rules Right' (Footprint Right') () ()
rules = Rules permits Map.empty (Rule () (\_ _ () -> Right ()))


-- | 誰が誰を登録・失効・縮小してよいか。
permits :: MayControl Right'
permits authority signed = \case
    Enrol e -> case succeeds e of
        Nothing -> mayEnrol (labelOf (grants e))
        -- 引き継ぐ登録は、前の登録を変えてよい者だけができる
        Just old -> sameLabel e old && any (mayStop unheld . labelOf . grants) (enrolmentOf old authority)
    Revoke p -> any (mayStop p . labelOf . grants) (enrolmentOf p authority)
    Withdraw p _ -> any (mayStop p . labelOf . grants) (enrolmentOf p authority)
    -- 今の OWL には、一度だけ使える主体も、鍵を渡した記録もない
    EnrolForOneUse _ -> False
    Entrust _ _ -> False
    where
        live = activePrincipals authority
        unheld = Principal (commitOf 0) (-1)
        relied = Map.elems (relies signed)
        uses right = any (Set.member right) relied
        -- 承認は、利用者とその利用者のパスキーの両方に頼る
        approvedBy p = uses (IsPerson p) && uses (KeyOf p)
        ownerApproved = or [approvedBy p | rights <- relied, Set.member Approve rights, IsPerson p <- Set.toList rights]
        allowed = ownerApproved || uses Unattended
        mayManage = uses Restore || uses Manage && allowed
        sameLabel e old = any ((== labelOf (grants e)) . labelOf . grants) (enrolmentOf old authority)
        mayEnrol = \case
            Just (IsDevice _) -> mayManage
            Just (IsPerson p) -> allowed && not (any (Set.member (IsPerson p) . grants) (everyEnrolment authority))
            Just (KeyOf p) ->
                any (Set.member (IsPerson p)) live
                    && ( ownerApproved
                            || approvedBy p
                            || uses Unattended && not (any (Set.member (KeyOf p)) live)
                            || uses Restore && any (Set.isSubsetOf (Set.fromList [IsPerson p, Approve])) live
                       )
            Just (SessionOf p _) -> approvedBy p
            Just Unattended -> allowed
            _ -> False
        mayStop target = \case
            Just (IsDevice _) -> mayManage
            Just (IsPerson _) -> allowed && ownerRemains target
            Just (KeyOf _) -> uses Restore || allowed && ownerRemains target
            Just (SessionOf _ d) -> uses (IsDevice d)
            -- 許しは並行して二つ登録されうる。ほかの許しが残ることは、外してよい理由にならない
            Just Unattended -> allowed && ownerWithKey (Map.delete target live)
            _ -> False
        -- 承認が必須の間は、パスキーを持つ利用者の Owner が一人は残る
        ownerRemains target =
            any (Set.member Unattended) others || ownerWithKey others
            where
                others = Map.delete target live
        ownerWithKey others =
            or
                [ any (Set.member (KeyOf p)) others
                | rights <- Map.elems others
                , Set.member Approve rights
                , IsPerson p <- Set.toList rights
                ]


-- | 権限の集まりの中の、主体の種類を示すもの。
labelOf :: Set Right' -> Maybe Right'
labelOf rights = listToMaybe (filter isLabel (Set.toList rights))
    where
        isLabel = \case
            Write -> False
            Manage -> False
            Approve -> False
            _ -> True


-- | 祖先の時点で有効な主体の、権限の集まり。
liveBefore :: [Int] -> Lineages -> Map Principal (Set Right')
liveBefore parents so =
    maybe
        Map.empty
        (\e -> activePrincipals (foldMap (fold' . authorityOf e . commitOf) parents))
        (judgedSoFar so)
    where
        fold' = fromMaybe mempty


footprintOf :: Bool -> Deed -> Lineages -> (Footprint Right', [(Subject, Int)])
footprintOf united d so = (Footprint own shape, [(s, at) | (at, (Just s, _)) <- zip [0 ..] controls])
    where
        own = commitOf (number d)
        known = foldMap (\p -> Map.findWithDefault Set.empty p (closures so)) (after d)
        live = liveBefore (after d) so
        rightsOf p = Map.findWithDefault Set.empty p live
        -- 祖先にある登録。有効で権限の多いものを、同じなら古いものを先に
        enrolledAs s =
            sortOn
                (\p -> (Map.notMember p live, negate (Set.size (rightsOf p))))
                [p | (s', p, n) <- reverse (introduced so), s' == s, Set.member n known]
        activeAs s = filter (`Map.member` live) (enrolledAs s)
        unknown = Principal own 99
        named s = fromMaybe unknown (listToMaybe (enrolledAs s))
        shape
            | united = Merge (Set.fromList (map commitOf (after d)))
            | Keep n <- act d =
                Resolution
                    (Set.fromList (map commitOf (after d)))
                    (Set.map commitOf (Set.difference known (Map.findWithDefault Set.empty n (closures so))))
                    signed
            | otherwise = case after d of
                [] -> Root signed numbered
                p : _ -> Events (commitOf p) signed numbered
        numbered = Map.fromList (zip [0 ..] (map snd controls))
        signed = case act d of
            Found -> Signed (Principal own 0) Set.empty (Map.singleton (Principal own 0) Set.empty)
            Recover _ _ -> Signed (named RootKey) Set.empty (Map.singleton (named RootKey) (Set.singleton Restore))
            _ ->
                Signed
                    (named (DeviceNo (by d)))
                    -- 承認にもサインインにも、使ったパスキーの署名が要る
                    ( Set.fromList
                        (map (named . KeyNo) ([k | ApprovedWith _ k <- [claim d]] <> [k | SignIn _ k _ <- [act d]]))
                    )
                    ( Map.unionsWith
                        Set.union
                        ( Map.singleton
                            (named (DeviceNo (by d)))
                            (Set.fromList [IsDevice (by d), if isMembership then Manage else Write])
                            : subject
                            : signIn
                            : [waiver | needsWaiver]
                        )
                    )
        waiver = Map.singleton (named Waiver) (Set.singleton Unattended)
        isMembership = case act d of
            AddDevice _ _ -> True
            ChangeRole _ _ -> True
            RevokeDevice _ -> True
            _ -> False
        subject = case claim d of
            Nameless -> Map.empty
            Named p -> Map.singleton (named (PersonNo p)) (Set.singleton (IsPerson p))
            InSession p s ->
                Map.fromList
                    ( [ (named (PersonNo p), Set.singleton (IsPerson p))
                      , (named (SessionNo s), Set.singleton (SessionOf p (by d)))
                      ]
                        <> [(k, Set.empty) | Just k <- [Map.lookup (named (SessionNo s)) (openedWith so)]]
                    )
            ApprovedWith p k ->
                Map.fromList
                    [
                        ( named (PersonNo p)
                        , Set.fromList
                            (IsPerson p : [Approve | needsOwner, Set.member Approve (rightsOf (named (PersonNo p)))])
                        )
                    , (named (KeyNo k), Set.singleton (KeyOf p))
                    ]
        signIn = case act d of
            SignIn p k _ ->
                Map.fromList
                    [(named (PersonNo p), Set.singleton (IsPerson p)), (named (KeyNo k), Set.singleton (KeyOf p))]
            _ -> Map.empty
        isOwner = \case
            ApprovedWith p _ -> Set.member Approve (rightsOf (named (PersonNo p)))
            _ -> False
        needsOwner = case act d of
            Enter -> False
            SignIn {} -> False
            SignOut _ -> False
            Keep _ -> False
            _ -> True
        needsWaiver = case (act d, claim d) of
            (Enter, _) -> False
            (SignIn {}, _) -> False
            (SignOut _, _) -> False
            (Keep _, ApprovedWith _ _) -> False
            -- 他人のパスキーを足せるのは Owner だけ。本人の承認か Owner の承認が要り、承認なしの許しでは代えられない
            (AddKey _ _, ApprovedWith _ _) -> False
            _ -> not (isOwner (claim d))
        controls = case act d of
            Found ->
                [ enrol (DeviceNo 0) (Set.insert (IsDevice 0) (deviceRights Peer.Owner)) Nothing
                , enrol RootKey (Set.singleton Restore) Nothing
                , enrol Waiver (Set.singleton Unattended) Nothing
                ]
            Enter -> []
            AddDevice n role -> [device n role (listToMaybe (enrolledAs (DeviceNo n)))]
            ChangeRole n role -> changed (DeviceNo n) (Set.insert (IsDevice n) (deviceRights role))
            RevokeDevice n -> stop (DeviceNo n)
            Recover n reset ->
                [ (Nothing, Revoke p)
                | (p, rights) <- Map.toList live
                , Just (IsDevice other) <- [labelOf rights]
                , other /= n
                ]
                    <> [device n Peer.Owner (listToMaybe (enrolledAs (DeviceNo n)))]
                    <> foldMap
                        ( \(p, k) ->
                            [(Nothing, Revoke old) | (old, rights) <- Map.toList live, Set.member (KeyOf p) rights]
                                <> [enrol (KeyNo k) (Set.singleton (KeyOf p)) Nothing]
                        )
                        reset
            Register p role -> [enrol (PersonNo p) (Set.insert (IsPerson p) (personRights role)) Nothing]
            ChangePersonRole p role -> changed (PersonNo p) (Set.insert (IsPerson p) (personRights role))
            Retire p -> stop (PersonNo p)
            AddKey p k -> [enrol (KeyNo k) (Set.singleton (KeyOf p)) Nothing]
            RevokeKey _ k -> stop (KeyNo k)
            SetPolicy ApprovalRequired -> [(Nothing, Revoke p) | p <- activeAs Waiver]
            SetPolicy ApprovalOptional | not (null (activeAs Waiver)) -> []
            SetPolicy ApprovalOptional -> [enrol Waiver (Set.singleton Unattended) Nothing]
            SignIn p _ s -> [enrol (SessionNo s) (Set.singleton (SessionOf p (by d))) Nothing]
            SignOut s -> stop (SessionNo s)
            Unite -> []
            Keep _ -> []
        enrol s rights old = (Just s, Enrol (Enrolment rights old (proofOf s)))
        device n role = enrol (DeviceNo n) (Set.insert (IsDevice n) (deviceRights role))
        stop s = case activeAs s of
            [] -> [(Nothing, Revoke (named s))]
            ps -> [(Nothing, Revoke p) | p <- ps]
        -- 権限が増えるなら引き継ぐ登録、減るなら縮小
        changed s wanted
            | Set.isSubsetOf wanted held =
                [ (Nothing, Withdraw p surplus)
                | p <- if null (activeAs s) then [named s] else activeAs s
                , let
                    surplus = Set.difference (rightsOf p) wanted
                , not (Set.null surplus)
                ]
            | otherwise = [enrol s wanted (Just (named s))]
            where
                held = rightsOf (named s)


commitDeed :: Bool -> Deed -> Lineages -> Lineages
commitDeed united d so =
    Lineages {
        judgedSoFar = Just grown
        , introduced = [(s, Principal (commitOf (number d)) at, number d) | (s, at) <- added] <> introduced so
        , closures =
            Map.insert
                (number d)
                (Set.insert (number d) (foldMap (\p -> Map.findWithDefault Set.empty p (closures so)) (after d)))
                (closures so)
        , footprints = prints
        , openedWith = Map.union (openedWith so) opened
        }
    where
        (print', added) = footprintOf united d so
        prints = Map.insert (number d) print' (footprints so)
        opened =
            Map.fromList
                [ (Principal (commitOf (number d)) at, key)
                | SignIn _ k _ <- [act d]
                , (SessionNo _, at) <- added
                , (KeyNo k', key, n) <- introduced so
                , k' == k
                , Set.member n (foldMap (\p -> Map.findWithDefault Set.empty p (closures so)) (after d))
                ]
        reading' i = pure (fromMaybe print' (Map.lookup (numberOf i) prints))
        grown = case judgedSoFar so of
            Nothing -> either (error . show) id (runIdentity (evaluate rules reading' print'))
            Just e -> evaluation (runIdentity (advance rules reading' [print'] e))
