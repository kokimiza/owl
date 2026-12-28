-- | 端末と利用者の記録を作って当てる、試験の道具（eyrie の設計書 8.11）。
module Support.Personnel
    ( Record (..)
    , basisAfter
    , fulfilling
    , recoveryKey
    , recordKey
    , written
    , writtenAt'
    , using
    , settledBook
    , put
    , putAll
    , phone
    , laptop
    , alice
    , bob
    , aliceKey
    , bobKey
    , keyNamed
    , bytes
    , signing
    , exchange
    , passkey
    , thePhone
    , code
    , theLaptop
    , theWaiver
    , asAlice
    , aliceSigns
    , asBob
    , bobSigns
    , approved
    , invite
    , inviteUntil
    , adding
    , welcoming
    , joining
    , addKey
    , rotated
    , device
    , person
    )
where

import Data.ByteString (ByteString)
import Data.Maybe (listToMaybe)
import Data.Time.Clock (UTCTime, addUTCTime)

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Actor.Invitation
import Domain.Actor.Registry
    ( ActorEvent (..)
    , ActorId
    , CredentialId
    , NewCredential (..)
    )
import Domain.Authority
import Domain.Authority.Carried
import Domain.Authority.Key
import Domain.Authority.Recorded
import Domain.Authority.Speaker (Speaker (..))
import Domain.Book
import Domain.Book.Step
import Domain.Event
import Domain.Membership (MemberRole (..), MembershipEvent (..), PeerId)
import Support.Fixtures
import Support.PasskeyFixture (testPublicKey)

import Domain.Actor.Registry qualified as Person
import Domain.Membership qualified as Membership


-- | 番号・知っている記録・使う主体・時刻・誰として書くか・イベント・付ける操作。
data Record = Record {
    number :: Int
    , knowing :: [Int]
    , by :: [(Enrolled Int, Subject)]
    , time :: UTCTime
    , saidBy :: Speaker
    , said :: [DomainEvent]
    , carries :: [Carried (Enrolled Int)]
    , isTaken :: Bool
    -- ^ 採用されたか。断られた記録の操作も、失効と登録は効いている
    }


-- | 知っている記録に付いた操作から求めた、書く時点の様子。並行した記録の操作は入らない。
basisAfter :: [Record] -> [Int] -> [(Enrolled Int, Subject)] -> Basis (Enrolled Int)
basisAfter history known who =
    Basis {
        standing = Standing (founded unstopped) (founded every)
        , lingering = Map.difference unstopped (founded unstopped)
        , used = using who
        , writer = fst <$> listToMaybe who
        , verifiers = Map.mapMaybe verifiedBy enrolments
        , holders =
            Map.fromListWith
                Set.union
                [ (name, Set.fromList (map (recipientIn (number r)) (Set.toList to) <> map fst (take 1 (by r))))
                | r <- seen
                , HandingKey name to <- map change (carries r)
                ]
        , issuers =
            Map.fromList
                [ (p, author) | r <- seen, (author, _) <- take 1 (by r), p <- Map.keys every, enrolledIn p == number r
                ]
        }
    where
        seen = [r | r <- history, number r `elem` known]
        unstopped = foldl' stop (Map.withoutKeys every spent) (map change (foldMap carries seen))
        founded = Map.filterWithKey \p _ -> enrolledIn p `notElem` [number r | r <- seen, not (isTaken r)]
        -- 復旧の鍵は一度しか使えない。使った記録の後では、有効な主体に入らない
        spent = Set.fromList [p | r <- seen, (p, RecoveryKey) <- by r]
        enrolments = Map.fromList [(Enrolled (number r) at, c) | r <- seen, (at, c) <- zip [0 ..] (carries r)]
        every = Map.mapMaybe (granted . change) enrolments
        recipientIn n = \case
            Already p -> p
            EnrolledAlong at -> Enrolled n at
        granted = \case
            Enrolling permissions _ _ -> Just permissions
            EnrollingSuccessor permissions -> Just permissions
            _ -> Nothing
        stop valid = \case
            Revoking p -> Map.delete p valid
            Withdrawing p surplus -> Map.adjust (`Set.difference` surplus) p valid
            _ -> valid


-- | 求められた操作を、正直に満たす。新しい鍵は、記録の番号から作る。
fulfilling :: Int -> Demand p -> Carried p
fulfilling n = \case
    Exactly carried -> carried
    NewSuccessor -> Carried (EnrollingSuccessor (permissionsOf RecoveryKey)) (Just (recoveryKey (100 + n)))
    NewKeyTo everyone -> Carried (HandingKey (recordKey n) everyone) Nothing


recoveryKey :: Int -> VerifyingKey
recoveryKey = RecoveryVerifier . assured . Membership.mkOrganizationRootKey . bytes


recordKey :: Int -> RecordKeyName
recordKey = assured . mkRecordKeyName . BS.replicate 16 . fromIntegral


written :: [Record] -> Int -> [Int] -> [(Enrolled Int, Subject)] -> [DomainEvent] -> Record
written = writtenAt' checkedNow


-- | イベントに要る操作を付けた記録。
writtenAt'
    :: UTCTime -> [Record] -> Int -> [Int] -> [(Enrolled Int, Subject)] -> [DomainEvent] -> Record
writtenAt' now history n known who events =
    Record {
        number = n
        , knowing = known
        , by = who
        , time = now
        , saidBy = speaking who
        , said = events
        , carries =
            either (error . show) (map (fulfilling n)) (requiredOf (basisAfter history known who) events)
        , isTaken = True
        }


-- | 使った利用者として書く。利用者の権限を使わなければ、名乗るだけ。
speaking :: [(Enrolled Int, Subject)] -> Speaker
speaking who = maybe (SaidToBe "owner") RegisteredAs (listToMaybe [p | (_, Person p _) <- who])


using :: [(Enrolled Int, Subject)] -> Uses (Enrolled Int)
using = Map.fromList . map (fmap permissionsOf)


put :: [Record] -> Judged Int -> Record -> Either Refusal (Judged Int)
put history judged r =
    step
        Standpoint {
            self = number r
            , knows = (`elem` knowing r)
            , speaker = saidBy r
            , writtenAt = time r
            , selfTx = mkId (number r)
            , backing = Backing (basisAfter history (knowing r) (by r)) (carries r)
            }
        (said r)
        judged


putAll :: [Record] -> Judged Int -> [Record] -> Either Refusal (Judged Int)
putAll history = foldl' (\judged r -> judged >>= \j -> if isTaken r then put history j r else Right j) . Right


-- | 0 根、1 端末の招待、2 復旧コードで alice と bob、3 記帳係の端末の追加。
settledBook :: BookState -> [Record]
settledBook created =
    foldl'
        (\above (n, who, events) -> above <> [written above n [0 .. n - 1] who events])
        []
        [
            ( 0
            , []
            , genesis <> [MembershipEvent (OrganizationCreated (mkId 90) rootKey phone (signing 1) (exchange 1))]
            )
        , (device, [thePhone, theWaiver], [invite 50, invite 51])
        ,
            ( person
            , [code]
            ,
                [ ActorEvent (ActorRegistered alice "alice" Person.Owner)
                , addKey alice "alice"
                , ActorEvent (ActorRegistered bob "bob" Person.Member)
                , addKey bob "bob"
                ]
            )
        , (3, approved, [adding 50 laptop 2 Bookkeeper])
        ]
    where
        genesis = maybe [] (pure . BookEvent . BookCreated) (bookIdentity created)
        rootKey = assured (Membership.mkOrganizationRootKey (bytes 9))


phone, laptop :: PeerId
phone = mkId 1
laptop = mkId 2


alice, bob :: ActorId
alice = mkId 11
bob = mkId 12


aliceKey, bobKey :: CredentialId
aliceKey = keyNamed "alice"
bobKey = keyNamed "bob"


keyNamed :: ByteString -> CredentialId
keyNamed = assured . Person.mkCredentialId


bytes :: Int -> ByteString
bytes n = BS.replicate 32 (fromIntegral n)


signing :: Int -> Membership.MemberSigningKey
signing = assured . Membership.mkMemberSigningKey . bytes


exchange :: Int -> Membership.MemberExchangeKey
exchange = assured . Membership.mkMemberExchangeKey . bytes


passkey :: CredentialId -> NewCredential
passkey c = NewCredential c testPublicKey "鍵"


device, person :: Int
device = 1
person = 2


thePhone
    , code
    , theWaiver
    , theLaptop
    , asAlice
    , aliceSigns
    , asBob
    , bobSigns
        :: (Enrolled Int, Subject)
thePhone = (Enrolled 0 0, Device phone Owner)
code = (Enrolled 0 1, RecoveryKey)
theWaiver = (Enrolled 0 2, Waiver)
theLaptop = (Enrolled 3 0, Device laptop Bookkeeper)
asAlice = (Enrolled person 1, Person alice Person.Owner)
aliceSigns = (Enrolled person 2, Passkey alice aliceKey)
asBob = (Enrolled person 3, Person bob Person.Member)
bobSigns = (Enrolled person 4, Passkey bob bobKey)


approved :: [(Enrolled Int, Subject)]
approved = [thePhone, asAlice, aliceSigns]


invite :: Int -> DomainEvent
invite n = inviteUntil n (addUTCTime 3600 checkedNow)


inviteUntil :: Int -> UTCTime -> DomainEvent
inviteUntil n expires =
    MembershipEvent
        ( PeerInvited
            (mkId n)
            phone
            expires
            (Membership.hashInvitationSecret (assured (Membership.mkInvitationSecret (bytes 1))))
        )


adding :: Int -> PeerId -> Int -> MemberRole -> DomainEvent
adding n d key role = MembershipEvent (PeerAdded (mkId n) d (signing key) (exchange key) role)


welcoming :: Int -> ActorId -> DomainEvent
welcoming n who =
    ActorEvent
        ( ActorInvited
            (mkId n)
            who
            (invitationKeyOf secret)
            (addUTCTime 3600 checkedNow)
        )


secret :: InvitationSecret
secret = assured (mkInvitationSecret (bytes 1))


-- | 招待を使って、その利用者にパスキーを足す。
joining :: Int -> ActorId -> ByteString -> [DomainEvent]
joining n who name = [ActorEvent (ActorJoined (mkId n) signature), addKey who name]
    where
        signature = signJoining secret (mkId 90) (mkId n) who (passkey (keyNamed name))


addKey :: ActorId -> ByteString -> DomainEvent
addKey who name = ActorEvent (CredentialAdded who (passkey (keyNamed name)))


rotated :: DomainEvent
rotated = MembershipEvent (DataKeyRotated 2)
