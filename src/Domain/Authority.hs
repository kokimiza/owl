{- | 誰が、誰を登録・失効・縮小してよいか（eyrie の設計書 8.7・8.11）。

端末・利用者・パスキーなどを、権限の集まりを持つ主体として扱う。主体を指す名前 @p@ は、記録の中の登録の位置で、ここでは中身を見ない。
渡された「使った権限」は、記録の側（eyrie）が、書いた時点で有効で、本人がその権限を持ち、鍵を持つ主体なら署名もあることを確かめて
から渡す。ここでは、その権限で足りるかだけを決める。
-}
module Domain.Authority
    ( Permission (..)
    , Subject (..)
    , permissionsOf
    , subjectOf
    , Proof (..)
    , proofOf
    , holdsKey
    , Uses
    , usedIn
    , authenticatedIn
    , approversIn
    , ownersApprovingIn
    , isEachAuthenticated
    , Standing (..)
    , Change (..)
    , Recipient (..)
    , readsRecords
    , hasUsableOwner
    , mayChange
    , mayStopLingering
    )
where

import Control.Monad (guard)
import Data.Data (Data)
import Data.Foldable (find)
import Data.List (partition)
import Data.Map.Strict (Map)
import Data.Set (Set)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Actor.Registry (ActorId, ActorRole, CredentialId, InvitationId, SessionId)
import Domain.Authority.Key (RecordKeyName)
import Domain.Membership (MemberRole, PeerId)

import Domain.Actor.Registry qualified as Person
import Domain.Membership qualified as Device


data Permission
    = -- | この端末である
      DeviceOf PeerId
    | Write
    | -- | 端末と利用者を管理する
      Manage
    | -- | この利用者である
      PersonOf ActorId
    | -- | 管理を承認する
      Approve
    | -- | この利用者のパスキーである
      PasskeyOf ActorId CredentialId
    | -- | この利用者の、この端末でのサインインである
      SessionOf ActorId PeerId SessionId
    | -- | この利用者への、一度だけ使える招待である
      InvitedAs ActorId InvitationId
    | -- | 復旧コードで開く鍵である
      Recovery
    | -- | 利用者の承認なしに、止めたり下げたりしてよい、という許しである。登録には使えない
      Unattended
    deriving stock (Data, Eq, Generic, Ord, Show)


data Subject
    = Device PeerId MemberRole
    | Person ActorId ActorRole
    | Passkey ActorId CredentialId
    | Session ActorId PeerId SessionId
    | Invitation ActorId InvitationId
    | RecoveryKey
    | Waiver
    deriving stock (Eq, Ord, Show)


permissionsOf :: Subject -> Set Permission
permissionsOf = \case
    Device d role -> Set.insert (DeviceOf d) case role of
        Device.Owner -> Set.fromList [Write, Manage]
        Device.Bookkeeper -> Set.singleton Write
        Device.Viewer -> Set.empty
    Person p role -> Set.insert (PersonOf p) case role of
        Person.Owner -> Set.singleton Approve
        Person.Member -> Set.empty
    Passkey p c -> Set.singleton (PasskeyOf p c)
    Session p d s -> Set.singleton (SessionOf p d s)
    Invitation p i -> Set.singleton (InvitedAs p i)
    RecoveryKey -> Set.singleton Recovery
    Waiver -> Set.singleton Unattended


-- | 権限の集まりが、ちょうど一つの種類の主体を表すなら、その主体。余分や不足があれば、どの主体でもない。
subjectOf :: Set Permission -> Maybe Subject
subjectOf permissions = do
    candidates <- case partition isName (Set.toList permissions) of
        ([name], _) -> Just (named name)
        _ -> Nothing
    find ((== permissions) . permissionsOf) candidates
    where
        isName = \case
            Write -> False
            Manage -> False
            Approve -> False
            _ -> True
        named = \case
            DeviceOf d -> map (Device d) [minBound ..]
            PersonOf p -> map (Person p) [minBound ..]
            PasskeyOf p c -> [Passkey p c]
            SessionOf p d s -> [Session p d s]
            InvitedAs p i -> [Invitation p i]
            Recovery -> [RecoveryKey]
            Unattended -> [Waiver]
            Write -> []
            Manage -> []
            Approve -> []


-- | 主体が本人だと、何で確かめるか。
data Proof
    = -- | 鍵を持たないので、確かめるものがない
      Keyless
    | -- | 権限を使うときに署名する
      SignsWhenUsed
    | -- | 登録されるときにも署名する。鍵を持つ本人の同意を示すだけで、権限には数えない（AU12）
      SignsFromEnrolment
    deriving stock (Bounded, Enum, Eq, Generic, Show)


proofOf :: Subject -> Proof
proofOf = \case
    Device _ _ -> SignsWhenUsed
    -- 持っていない鍵を登録すると、本人が使えないまま、一つ目のパスキーの枠を塞ぐ
    Passkey _ _ -> SignsFromEnrolment
    -- 招待の秘密そのものが鍵になる
    Invitation _ _ -> SignsWhenUsed
    RecoveryKey -> SignsWhenUsed
    Person _ _ -> Keyless
    Session {} -> Keyless
    Waiver -> Keyless


holdsKey :: Subject -> Bool
holdsKey = (/= Keyless) . proofOf


-- | 記録が使った、主体ごとの権限。
type Uses p = Map p (Set Permission)


-- | 本人だと確かめられた利用者。パスキーが署名したか、書いた端末自身でのサインインが続いている。
authenticatedIn :: Uses p -> Set ActorId
authenticatedIn uses = Set.fromList (foldMap known used)
    where
        used = Set.toList (usedIn uses)
        known = \case
            PasskeyOf p _ -> [p]
            SessionOf p d _ | DeviceOf d `elem` used -> [p]
            _ -> []


-- | 利用者の権限を使うなら、その本人だと確かめられているか。名乗っただけの利用者の権限や、別の利用者のパスキーでは使えない。
isEachAuthenticated :: Uses p -> Bool
isEachAuthenticated uses =
    and [p `Set.member` authenticatedIn uses | PersonOf p <- Set.toList (usedIn uses)]
        && all isNamed uses
    where
        -- 承認の権限は、誰のものかと一緒に使う
        isNamed permissions = Set.notMember Approve permissions || not (null [p | PersonOf p <- Set.toList permissions])


-- | この記録そのものに、パスキーで署名した利用者。サインインでは代えられない。
approversIn :: Uses p -> Set ActorId
approversIn uses = Set.fromList [p | PasskeyOf p _ <- Set.toList permissions, PersonOf p `Set.member` permissions]
    where
        permissions = usedIn uses


-- | そのうち、管理を承認できる Owner として署名した利用者。
ownersApprovingIn :: Uses p -> Set ActorId
ownersApprovingIn uses =
    Set.fromList
        [ p
        | permissions <- Map.elems uses
        , Approve `Set.member` permissions
        , PersonOf p <- Set.toList permissions
        , p `Set.member` approversIn uses
        ]


usedIn :: Uses p -> Set Permission
usedIn = foldMap id


-- | 書いた時点の、主体の様子。有効な主体がいま持っている権限と、これまでのすべての登録が、登録したときに与えた権限。
data Standing p = Standing {
    active :: Map p (Set Permission)
    , enrolled :: Map p (Set Permission)
    }


data Change p
    = -- | 登録。引き継ぐ前の登録と、本人だと何で確かめるか
      Enrolling (Set Permission) (Maybe p) Proof
    | -- | 一度だけ使える主体の、後継の登録
      EnrollingSuccessor (Set Permission)
    | Revoking p
    | Withdrawing p (Set Permission)
    | -- | 記録の鍵を渡す
      HandingKey RecordKeyName (Set (Recipient p))
    deriving stock (Eq, Generic, Show)


-- | 記録の鍵を渡す相手。同じ記録で登録する主体は、まだ名前がないので、付いている操作の何番目かで指す。
data Recipient p
    = Already p
    | EnrolledAlong Int
    deriving stock (Eq, Generic, Ord, Show)


-- | 記録の鍵を渡される主体か。利用者やパスキーは、端末を通して読むので、鍵を持たない。
readsRecords :: Set Permission -> Bool
readsRecords permissions = case subjectOf permissions of
    Just (Device _ _) -> True
    Just RecoveryKey -> True
    _ -> False


-- | パスキーを持つ利用者の Owner がいるか。渡すのは、有効な主体の権限。
hasUsableOwner :: Map p (Set Permission) -> Bool
hasUsableOwner among =
    or
        [ any (any (isKeyOf p)) among
        | permissions <- Map.elems among
        , Just (Person p Person.Owner) <- [subjectOf permissions]
        ]


isKeyOf :: ActorId -> Permission -> Bool
isKeyOf p = \case PasskeyOf p' _ -> p == p'; _ -> False


{- | 断られた記録で登録された主体を、止めてよいか。求める権限は、採用された登録を止めるときと同じである。止める相手としてだけ
数えるので、有効な主体やこれまでの登録とは別に受け取る。
-}
mayStopLingering :: Ord p => Map p (Set Permission) -> Standing p -> Uses p -> p -> Bool
mayStopLingering lingering standing uses = mayChange standing {enrolled = lingering} uses . Revoking


mayChange :: Ord p => Standing p -> Uses p -> Change p -> Bool
mayChange standing uses change =
    isEachAuthenticated uses && case change of
        Enrolling permissions before proof -> any (mayEnrol before proof) (subjectOf permissions)
        EnrollingSuccessor permissions -> uses' Recovery && permissions == permissionsOf RecoveryKey
        Revoking p -> any (mayStop p) (Map.lookup p (enrolled standing) >>= subjectOf)
        Withdrawing p taken -> any (mayStop p) (lowered p taken)
        -- 同じ記録のほかの変更は、ここからは見えない。過不足がないことは、"Domain.Authority.Carried" で確かめる
        HandingKey _ recipients ->
            managesDevices
                && and [any readsRecords (Map.lookup p (active standing)) | Already p <- Set.toList recipients]
    where
        uses' = (`Set.member` usedIn uses)
        approvedBy p = p `Set.member` approversIn uses
        isInvitationTo p = \case InvitedAs p' _ -> p == p'; _ -> False
        ownerApproved = not (Set.null (ownersApprovingIn uses))
        -- 止めることと下げることは、許しでもできる。ただし、許しは端末の役割の代わりにはならない
        administers = ownerApproved || uses' Unattended && uses' Manage
        managesDevices = uses' Recovery || uses' Manage && administers
        -- 新しい権限を与えるには、許しでは足りず、Owner の承認か復旧の鍵が要る
        introducesDevices = uses' Recovery || uses' Manage && ownerApproved
        -- 承認が必須なら、復旧の鍵で利用者は増やせない。Owner のパスキーを作り直してから、承認する
        introducesPeople = ownerApproved || uses' Recovery && holdsName Unattended (active standing)
        -- パスキーを持つ Owner がいなければ、作り直す相手もいない。一人だけであることと、並行して別の Owner が現れて
        -- いないことは、"Domain.Book.Step.Restoration" で確かめる
        restoresOwner =
            uses' Recovery && not (holdsName Unattended (active standing) || hasUsableOwner (active standing))
        introducesPerson role = introducesPeople || restoresOwner && role == Person.Owner

        mayEnrol before proof subject =
            proof == proofOf subject && case before of
                Nothing -> mayIntroduce subject
                Just old -> any (`maySucceed` subject) (Map.lookup old (enrolled standing) >>= subjectOf)
        -- パスキーなどの引き継ぎを許すと、本人の承認なしに、本人のパスキーを足せてしまう
        maySucceed old new = case (old, new) of
            (Device d _, Device d' _) -> d == d' && introducesDevices
            (Person p _, Person p' role) -> p == p' && introducesPerson role
            _ -> False
        mayIntroduce = \case
            Device _ _ -> introducesDevices
            Person p role -> introducesPerson role && not (holdsName (PersonOf p) (enrolled standing))
            -- 誰かが一度でも登録したパスキーは、ほかの人にも、同じ人にも登録し直せない
            Passkey p c ->
                not (any (any (isPasskey c)) (enrolled standing))
                    && ( mayGiveKeyTo p
                            || restoresOwner && isPresentOrNew p
                            || any (isInvitationTo p) (usedIn uses) && holdsName (PersonOf p) (active standing)
                            || uses' Recovery && any (== permissionsOf (Person p Person.Owner)) (active standing)
                       )
            Session p d _ -> approvedBy p && uses' (DeviceOf d)
            Invitation p _ -> mayGiveKeyTo p
            Waiver -> ownerApproved
            RecoveryKey -> False

        -- まだ登録されていない利用者は、同じ記録で登録する。外した利用者には足せない
        mayGiveKeyTo p =
            isPresentOrNew p
                && ( ownerApproved
                        || approvedBy p
                        || introducesPeople && not (hasPasskey p (active standing))
                   )

        isPresentOrNew p = holdsName (PersonOf p) (active standing) || not (holdsName (PersonOf p) (enrolled standing))

        -- 取り上げた残りが、同じ主体の下の役割になるときだけ
        lowered p taken = do
            held <- Map.lookup p (active standing)
            before <- subjectOf held
            after <- subjectOf (Set.difference held taken)
            guard (before /= after && taken `Set.isSubsetOf` held)
            pure before
        mayStop p = \case
            Device _ _ -> managesDevices
            Person _ _ -> administers && ownerRemainsWithout p
            Passkey _ _ -> uses' Recovery || administers && ownerRemainsWithout p
            Session _ d _ -> uses' (DeviceOf d)
            Invitation invited i -> uses' (InvitedAs invited i) || uses' Recovery || administers
            -- 許しは並行して二つ登録されうる。ほかの許しが残ることは、外してよい理由にならない
            Waiver -> administers && hasUsableOwner (Map.delete p (active standing))
            -- 使うほかに終わらせる方法がない
            RecoveryKey -> False
        -- 承認が必須の間は、パスキーを持つ利用者の Owner が一人は残る
        ownerRemainsWithout p = holdsName Unattended others || hasUsableOwner others
            where
                others = Map.delete p (active standing)
        holdsName name = any (Set.member name)
        hasPasskey p = any (any (isKeyOf p))
        isPasskey c = \case PasskeyOf _ c' -> c == c'; _ -> False
