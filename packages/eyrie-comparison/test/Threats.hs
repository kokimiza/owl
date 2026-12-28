-- | 攻撃の試験の道具：根の主体、記録の組み立て、届く順をすべて試す判定。
module Threats where

import Data.ByteString (ByteString)
import Data.Foldable (for_)
import Data.Functor.Identity (runIdentity)
import Data.List (permutations)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Domain.Actor.Registry (ActorId)
import Domain.Authority hiding (Change, Standing (..))
import Domain.Membership (MemberRole (..), PeerId)
import Domain.Shared.Id (Id (..))
import Eyrie
import Eyrie.Testing.Scenario (sampleId)
import Infrastructure.Lineage.Ruling
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.UUID.Types qualified as UUID
import Domain.Actor.Registry qualified as Person


type Commit' = Footprint Permission


type Evaluated = Evaluation Permission () Impersonates


type' :: Int -> Id k
type' n = Id (UUID.fromWords 0 0 0 (fromIntegral n))


phone, laptop, theirs :: PeerId
phone = type' 1
laptop = type' 2
theirs = type' 9


keyNamed :: ByteString -> Person.CredentialId
keyNamed = fromMaybe (error "credential id") . Person.mkCredentialId


alice, bob :: ActorId
alice = type' 11
bob = type' 12


-- | 根が登録した主体。alice は Owner、bob はそうでない利用者で、どちらもパスキーを持つ。
data Known = Phone | Laptop | Alice | Bob | AliceKey | BobKey | Code | Allowance
    deriving stock (Bounded, Enum, Eq, Show)


subject :: Known -> Subject
subject = \case
    Phone -> Device phone Owner
    Laptop -> Device laptop Owner
    Alice -> Person alice Person.Owner
    Bob -> Person bob Person.Member
    AliceKey -> Passkey alice (keyNamed "alice")
    BobKey -> Passkey bob (keyNamed "bob")
    Code -> RecoveryKey
    Allowance -> Waiver


at :: Known -> Principal
at = Principal (sampleId 0) . fromEnum


enrolling :: Maybe Principal -> Subject -> Control Permission
enrolling old s = Enrol (Enrolment (permissionsOf s) old asked)
    where
        asked = case proofOf s of
            Keyless -> NoProof
            SignsWhenUsed -> ItsSignature
            SignsFromEnrolment -> ItsSignatureThroughout


successor :: Control Permission
successor = EnrolForOneUse (permissionsOf RecoveryKey)


-- | 最初の記録。承認が必須なら、許しを登録しない。
founded :: Bool -> Commit'
founded required =
    Footprint
        (sampleId 0)
        (Root (Signed (at Phone) Set.empty (Map.singleton (at Phone) Set.empty)) controls)
    where
        controls =
            Map.fromList
                [ (fromEnum k, if k == Code then successor else already (enrolling Nothing (subject k)))
                | k <- [minBound ..]
                , k /= Allowance || not required
                ]
        -- 本物の根は、パスキーを登録しない。試験を短くするために、登録し終えたものとして置く
        already = \case
            Enrol e | proof e == ItsSignatureThroughout -> Enrol e {proof = ItsSignature}
            control -> control


-- | 番号、親、書いた者、連名、頼る主体と使う権限、支配イベント。足すパスキーは、自分の登録に署名する。
written
    :: Int
    -> Int
    -> Principal
    -> [Principal]
    -> [(Principal, Set Permission)]
    -> [Control Permission]
    -> Commit'
written i parent who with uses controls =
    Footprint
        (sampleId i)
        ( Events
            (sampleId parent)
            (Signed who (Set.fromList (with <> newcomers)) (Map.fromList uses))
            (Map.fromList (zip [0 ..] controls))
        )
    where
        newcomers =
            [Principal (sampleId i) n | (n, Enrol e) <- zip [0 ..] controls, proof e == ItsSignatureThroughout]


-- | その端末が、すべての権限を使って書く。
from :: Known -> [Known] -> Int -> Int -> [Control Permission] -> Commit'
from who also i parent =
    written
        i
        parent
        (at who)
        [at k | k <- also, holdsKey (subject k)]
        [(at k, permissionsOf (subject k)) | k <- who : also]


-- | 記帳だけ。
entry :: Int -> Int -> Principal -> PeerId -> Commit'
entry i parent who device = written i parent who [] [(who, Set.fromList [DeviceOf device, Write])] []


-- | 復旧コードを使って、後継（0）と一緒に行う。
withCode :: Int -> Int -> [Control Permission] -> Commit'
withCode i parent more =
    written i parent (at Code) [] [(at Code, permissionsOf RecoveryKey)] (successor : more)


-- | 復旧コードでの復旧。後継（0）と、新しい端末（1）を登録する。
recovering :: Int -> Int -> Principal -> PeerId -> [Control Permission] -> Commit'
recovering i parent code device more =
    written
        i
        parent
        code
        []
        [(code, permissionsOf RecoveryKey)]
        ([successor, enrolling Nothing (Device device Owner)] <> more)


-- | 本人だと確かめられない利用者の権限を使っている。
data Impersonates = Impersonates
    deriving stock (Eq, Show)


-- | 届く順に一つずつ当てる。親が届いていないものは、届くまで待たせる。
arriving :: Map Principal CommitId -> Bool -> [Commit'] -> Evaluated
arriving = arrivingBut Set.empty


-- | 番号を挙げた記録を、本文が操作と合わないものとして、規則に断らせる。
arrivingBut :: Set Int -> Map Principal CommitId -> Bool -> [Commit'] -> Evaluated
arrivingBut mismatched choice required commits = fst (foldl' arrive (begun, []) commits)
    where
        rules =
            Rules
                ruled
                choice
                ( Rule
                    ()
                    ( \_ c () ->
                        if isGenuine c && identity c `Set.notMember` Set.map sampleId mismatched
                            then Right ()
                            else Left Impersonates
                    )
                )
        isGenuine = all (isEachAuthenticated . relies) . signedBy . shapeOf
        shapeOf (Footprint _ shape) = shape
        table = Map.fromList [(i, c) | c@(Footprint i _) <- founded required : commits]
        fetching i = pure (fromMaybe (founded required) (Map.lookup i table))
        begun = either (error . show) id (runIdentity (evaluate rules fetching (founded required)))
        arrive (e, held) c = settling e (held <> [c])
        settling e commits'
            | null left || length left == length commits' = (evaluation progress, left)
            | otherwise = settling (evaluation progress) left
            where
                progress = runIdentity (advance rules fetching commits' e)
                left = [w | w@(Footprint i _) <- commits', Map.member i (refusedEntry progress)]


data Outcome = In | Refused | Beyond | Unjoined
    deriving stock (Eq, Show)


-- | どの順で届いても同じになる採否。順によって違えば落とす。
judging :: Map Principal CommitId -> Bool -> [Commit'] -> IO [(Int, Outcome)]
judging = judgingBut Set.empty


judgingBut :: Set Int -> Map Principal CommitId -> Bool -> [Commit'] -> IO [(Int, Outcome)]
judgingBut mismatched choice required commits = case map outcomes (permutations commits) of
    [] -> pure []
    one : others -> one <$ for_ others (`shouldBe` one)
    where
        outcomes order =
            [ (n, outcome j)
            | (n, Just j) <-
                map
                    (fmap (judgementOf (arrivingBut mismatched choice required order)))
                    [(n, sampleId n) | n <- [1 .. 9]]
            ]
        outcome = \case
            Adopted -> In
            BeyondBoundary _ -> Beyond
            DoesNotJoin _ -> Unjoined
            _ -> Refused


required', optional :: Bool
required' = True
optional = False


-- | Owner の端末と、パスキーで承認した Owner。
approved :: Int -> Int -> [Control Permission] -> Commit'
approved = from Phone [Alice, AliceKey]
