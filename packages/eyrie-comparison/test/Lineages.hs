{- | 操作の列を eyrie のコミットに直す。OWL を載せ替えるときの、対応の下書きでもある。

主体は、端末・利用者・パスキー・サインインと、組織の復旧の鍵、そして「承認なしで管理してよい」という許しの六種類。許しを主体にすると、
承認を必須にすることが失効になり、並行していても、先に進んだ方ではなく厳しい方が勝つ。
-}
module Lineages
    ( Right' (..)
    , Lineages (..)
    , noLineages
    , changesPeople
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
import Domain.Shared.Id (Id (..))
import Eyrie
import Infrastructure.Lineage.Ruling

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.UUID.Types qualified as UUID
import Domain.Actor.Registry qualified as Actor
import Domain.Authority qualified as Owl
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
    | KeyOf Person Key
    | SessionOf Person Device Session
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
    KeyNo _ -> ItsSignatureThroughout
    RootKey -> ItsSignature
    PersonNo _ -> NoProof
    SessionNo _ -> NoProof
    Waiver -> NoProof


rules :: Rules Right' (Footprint Right') () ()
rules = Rules (endorsedBy inOwl permits) Map.empty (Rule () (\_ _ () -> Right ()))


{- | 誰が誰を登録・失効・縮小してよいかは、OWL の規則が決める。

今の OWL は、承認が任意なら、許しだけで登録できる。載せ替えでは、復旧コードかパスキーが要る。比べる履歴では、許しでの登録を、
復旧コードを添えたものとみなす。そうしないと、端末が一台も増えず、比べるものがなくなる。違いそのものは "ThreatSpec" で確かめる。
-}
permits :: MayControl Right'
permits authority signed control = ruledBy inOwl authority signed {relies = vouched (relies signed)} control
    where
        vouched uses = case control of
            Enrol e | any (Set.member Manage) uses, not (addsAnotherKey (grants e)) -> Set.map withCode <$> uses
            _ -> uses
        -- 復旧コードなら、Owner のパスキーを作り直せる。許しでは、二つ目は足せなかった
        addsAnotherKey granted =
            or
                [ any (isKeyOf p) held
                | KeyOf p _ <- Set.toList granted
                , held <- Map.elems (activePrincipals authority)
                ]
        isKeyOf p = \case KeyOf p' _ -> p == p'; _ -> False
        withCode = \case
            Unattended -> Restore
            other -> other


inOwl :: Set Right' -> Set Owl.Permission
inOwl = Set.map \case
    IsDevice d -> Owl.DeviceOf (mkId (100 + d))
    Write -> Owl.Write
    Manage -> Owl.Manage
    IsPerson p -> Owl.PersonOf (mkId (200 + p))
    Approve -> Owl.Approve
    KeyOf p k -> Owl.PasskeyOf (mkId (200 + p)) (keyIn k)
    SessionOf p d s -> Owl.SessionOf (mkId (200 + p)) (mkId (100 + d)) (mkId (300 + s))
    Restore -> Owl.Recovery
    Unattended -> Owl.Unattended


keyIn :: Key -> Actor.CredentialId
keyIn k = fromMaybe (error "credential id") (Actor.mkCredentialId (BS.pack [1, fromIntegral k]))


mkId :: Int -> Id k
mkId n = Id (UUID.fromWords 0 0 0 (fromIntegral n))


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
        -- 足すパスキーも、自分の登録に署名する
        signed = asSigned {cosigners = cosigners asSigned <> newcomers}
        newcomers =
            Set.fromList
                [Principal own at | (at, (_, Enrol e)) <- zip [0 ..] controls, proof e == ItsSignatureThroughout]
        asSigned = case act d of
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
                            ( Set.fromList
                                (IsDevice (by d) : if isMembership then [Manage] else Write : [Manage | managesPeople || resolves])
                            )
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
        -- 利用者の登録簿の変更には、端末の側にも管理の権限が要る。なければ、使ったと書かずに断られる
        managesPeople = changesPeople (act d) && Set.member Manage (rightsOf (named (DeviceNo (by d))))
        -- 承認のない解決には、管理の権限が要る
        resolves = case act d of
            Keep _ -> needsWaiver && Set.member Manage (rightsOf (named (DeviceNo (by d))))
            _ -> False
        subject = case claim d of
            Nameless -> Map.empty
            -- 名乗っただけの利用者の権限は使えない。まだ有効かどうかだけを頼る
            Named p -> Map.singleton (named (PersonNo p)) Set.empty
            InSession p s ->
                Map.fromList
                    ( [ (named (PersonNo p), Set.singleton (IsPerson p))
                      , (named (SessionNo s), Set.singleton (SessionOf p (by d) s))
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
                    , (named (KeyNo k), Set.singleton (KeyOf p k))
                    ]
        signIn = case act d of
            SignIn p k _ ->
                Map.fromList
                    [(named (PersonNo p), Set.singleton (IsPerson p)), (named (KeyNo k), Set.singleton (KeyOf p k))]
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
                , (Just RootKey, EnrolForOneUse (Set.singleton Restore))
                , enrol Waiver (Set.singleton Unattended) Nothing
                ]
            Enter -> []
            AddDevice n role -> [device n role (listToMaybe (enrolledAs (DeviceNo n)))]
            ChangeRole n role -> changed (DeviceNo n) (Set.insert (IsDevice n) (deviceRights role))
            RevokeDevice n -> stop (DeviceNo n)
            Recover n reset ->
                (Just RootKey, EnrolForOneUse (Set.singleton Restore))
                    : [ (Nothing, Revoke p)
                      | (p, rights) <- Map.toList live
                      , Just (IsDevice other) <- [labelOf rights]
                      , other /= n
                      ]
                        <> [device n Peer.Owner (listToMaybe (enrolledAs (DeviceNo n)))]
                        <> foldMap
                            ( \(p, k) ->
                                [ (Nothing, Revoke old)
                                | (old, rights) <- Map.toList live
                                , or [p' == p | KeyOf p' _ <- Set.toList rights]
                                ]
                                    <> [enrol (KeyNo k) (Set.singleton (KeyOf p k)) Nothing]
                            )
                            reset
            Register p role -> [enrol (PersonNo p) (Set.insert (IsPerson p) (personRights role)) Nothing]
            ChangePersonRole p role -> changed (PersonNo p) (Set.insert (IsPerson p) (personRights role))
            Retire p -> stop (PersonNo p)
            AddKey p k -> [enrol (KeyNo k) (Set.singleton (KeyOf p k)) Nothing]
            RevokeKey _ k -> stop (KeyNo k)
            SetPolicy ApprovalRequired -> [(Nothing, Revoke p) | p <- activeAs Waiver]
            SetPolicy ApprovalOptional | not (null (activeAs Waiver)) -> []
            SetPolicy ApprovalOptional -> [enrol Waiver (Set.singleton Unattended) Nothing]
            SignIn p _ s -> [enrol (SessionNo s) (Set.singleton (SessionOf p (by d) s)) Nothing]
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


-- | 利用者・パスキー・承認の方針を変える操作か。
changesPeople :: Act -> Bool
changesPeople = \case
    Register _ _ -> True
    ChangePersonRole _ _ -> True
    Retire _ -> True
    AddKey _ _ -> True
    RevokeKey _ _ -> True
    SetPolicy _ -> True
    _ -> False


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
