{- | 盗まれた端末・漏れた復旧コード・なりすましを、OWL の権限の規則（"Domain.Authority"）を渡した eyrie で試す（eyrie の設計書 8.11）。

並行する記録は、届く順をすべて並べ替えても同じ答えになることを確かめる。署名そのものの検査は、eyrie の @ImpostorSpec@ で試す。
-}
module ThreatSpec (spec) where

import Data.ByteString (ByteString)
import Data.Foldable (for_, toList)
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
import Eyrie.Testing.Scenario (sampleId, sampleKey)
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.UUID.Types qualified as UUID
import Domain.Actor.Registry qualified as Person

import Ruling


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
arriving choice required commits = fst (foldl' arrive (begun, []) commits)
    where
        rules = Rules ruled choice (Rule () (\_ c () -> if isGenuine c then Right () else Left Impersonates))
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
judging choice required commits = case map outcomes (permutations commits) of
    [] -> pure []
    one : others -> one <$ for_ others (`shouldBe` one)
    where
        outcomes order =
            [ (n, outcome j)
            | (n, Just j) <-
                map (fmap (judgementOf (arriving choice required order))) [(n, sampleId n) | n <- [1 .. 9]]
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


spec :: Spec
spec = describe "8.11 盗難・漏洩・なりすまし" do
    describe "失効した端末" do
        let
            revoked parent = approved 1 parent [Revoke (at Laptop)]
        it "失効を知らないふりをして古い親に書いても、どの順で届いても受け入れない" do
            judging Map.empty required' [revoked 0, entry 2 0 (at Laptop) laptop, entry 3 2 (at Laptop) laptop]
                `shouldReturn` [(1, In), (2, Beyond), (3, Beyond)]
            judging Map.empty required' [revoked 0, entry 2 1 (at Laptop) laptop]
                `shouldReturn` [(1, In), (2, Refused)]

        it "失効させた端末が、失効の前に受け取っていた記録は残る" $
            judging Map.empty required' [entry 2 0 (at Laptop) laptop, revoked 2]
                `shouldReturn` [(1, In), (2, In)]

        it "失効の外で登録させた端末は、書くことも、盗まれた端末の記録を裏書きすることもできない" $
            judging
                Map.empty
                optional
                [ revoked 0
                , from Laptop [Alice, AliceKey] 2 0 [enrolling Nothing (Device theirs Owner)]
                , entry 3 2 (Principal (sampleId 2) 0) theirs
                ]
                `shouldReturn` [(1, In), (2, Beyond), (3, Beyond)]

        it "失効させた者が見ていた登録は残るので、一緒に失効させる" do
            let
                enrolled' = from Laptop [Alice, AliceKey] 2 0 [enrolling Nothing (Device theirs Owner)]
                writes parent = entry 3 parent (Principal (sampleId 2) 0) theirs
            judging Map.empty optional [enrolled', revoked 2, writes 1]
                `shouldReturn` [(1, In), (2, In), (3, In)]
            judging
                Map.empty
                optional
                [enrolled', approved 1 2 [Revoke (at Laptop), Revoke (Principal (sampleId 2) 0)], writes 2]
                `shouldReturn` [(1, In), (2, In), (3, Beyond)]

        it "FR-EYR-131 盗まれた端末が先に配った鍵では、書かない" do
            let
                handing n = Entrust (sampleKey n) (Set.singleton (Enrolled (at Phone)))
                commits =
                    [ from Laptop [Allowance] 2 0 [handing 7]
                    , approved 1 0 [Revoke (at Laptop), handing 1]
                    ]
            for_ (permutations commits) \order ->
                safeKeys (at Phone) (sampleId 1) (arriving Map.empty optional order)
                    `shouldBe` Set.singleton (sampleKey 1)

    describe "復旧コード" do
        let
            mine = recovering 1 0 (at Code) (type' 21) []
            theirs' = recovering 2 0 (at Code) theirs [Revoke (at Phone)]
            after' = [entry 3 1 (device 1) (type' 21), entry 4 2 (device 2) theirs]
            device n = Principal (sampleId n) 1
            joined = Footprint (sampleId 5) (Merge (Set.fromList (map sampleId [3, 4])))
            keeping n = Map.singleton (at Code) (sampleId n)
        it "使ったことを知る者は、同じコードをもう使えない" $
            judging Map.empty required' [mine, recovering 2 1 (at Code) theirs []]
                `shouldReturn` [(1, In), (2, Refused)]

        it "並行して二度使われたら、二つの枝は一つにならない" do
            judging Map.empty required' ([mine, theirs', joined] <> after')
                `shouldReturn` [(1, In), (2, In), (3, In), (4, In), (5, Unjoined)]
            let
                e = arriving Map.empty required' ([mine, theirs'] <> after')
            contested e `shouldBe` Map.singleton (at Code) (Set.fromList (map sampleId [1, 2]))
            isAgreed e `shouldBe` False

        it "違う方を選んだ二台は、同じ履歴を持っても混ざらず、互いの枝を断ったと分かる" do
            let
                everything = [mine, theirs', joined] <> after'
            judging (keeping 1) required' everything
                `shouldReturn` [(1, In), (2, Refused), (3, In), (4, Refused), (5, Refused)]
            judging (keeping 2) required' everything
                `shouldReturn` [(1, Refused), (2, In), (3, Refused), (4, In), (5, Refused)]
            for_ [(1, 2), (2, 1)] \(kept, other) -> do
                let
                    e = arriving (keeping kept) required' everything
                isAgreed e `shouldBe` True
                case judgementOf e (sampleId other) of
                    Just (Unauthorised reasons) ->
                        toList reasons `shouldBe` [NotChosen (at Code) (sampleId kept)]
                    unexpected -> expectationFailure (show unexpected)

        it "盗まれた Owner の端末が、ほかの端末をすべて失効させて締め出しても、復旧コードで取り戻せる" do
            let
                lockedOut = from Laptop [Allowance] 1 0 [Revoke (at Phone)]
                back parent = recovering 2 parent (at Code) (type' 21) [Revoke (at Laptop)]
                mineAgain = entry 3 2 (Principal (sampleId 2) 1) (type' 21)
                theirsLater = [entry 4 1 (at Laptop) laptop, entry 5 2 (at Laptop) laptop]
            judging Map.empty optional ([lockedOut, back 1, mineAgain] <> theirsLater)
                `shouldReturn` [(1, In), (2, In), (3, In), (4, Beyond), (5, Refused)]
            -- 締め出されたことを知らずに復旧しても、取り戻せる
            judging Map.empty optional [lockedOut, back 0, mineAgain]
                `shouldReturn` [(1, Beyond), (2, In), (3, In)]

    describe "盗んだ端末からの登録" do
        let
            newcomers =
                [ Device theirs Owner
                , Device theirs Viewer
                , Person (type' 13) Person.Owner
                , Passkey alice (keyNamed "theirs")
                , RecoveryKey
                , Waiver
                ]
            enrols write s = write 1 0 [enrolling Nothing s]
        it "MB2 AU5 承認が必須なら、パスキーなしには、端末も利用者も登録できない" $
            for_ newcomers \s ->
                for_ [from Phone [], from Phone [Alice], from Phone [Bob, BobKey], from Phone [Alice, BobKey]] \write ->
                    judging Map.empty required' [enrols write s] `shouldReturn` [(1, Refused)]

        it "FR-EYR-142 パスキーの署名を得ずに、承認を得たと書いても、登録できない" $
            for_ newcomers \s -> do
                let
                    Footprint i shape = enrols approved s
                    unsigned = case shape of
                        Events parent signed controls -> Events parent signed {cosigners = Set.empty} controls
                        _ -> shape
                judging Map.empty required' [Footprint i unsigned] `shouldReturn` [(1, Refused)]

        it "FR-EYR-143 AU12 足すパスキーの署名がなければ、Owner が承認しても、登録できない" do
            let
                adding = approved 1 0 [enrolling Nothing (Passkey bob (keyNamed "new"))]
                keeping with (Footprint i shape) = Footprint i case shape of
                    Events parent signed controls -> Events parent signed {cosigners = Set.filter with (cosigners signed)} controls
                    _ -> shape
                isNew = (== sampleId 1) . enrolledIn
            judging Map.empty required' [adding] `shouldReturn` [(1, In)]
            judging Map.empty required' [keeping (not . isNew) adding] `shouldReturn` [(1, Refused)]
            -- 足すパスキーの署名だけでは、承認の代わりにならない
            judging Map.empty required' [keeping isNew adding] `shouldReturn` [(1, Refused)]
            judging Map.empty required' [from Phone [] 1 0 [enrolling Nothing (Passkey bob (keyNamed "new"))]]
                `shouldReturn` [(1, Refused)]

        it "Owner でない端末は、承認が任意でも、登録できない" do
            let
                lowered = approved 2 0 [Withdraw (at Laptop) (Set.singleton Manage)]
                bookkeeper s =
                    written
                        1
                        2
                        (at Laptop)
                        []
                        [(at Laptop, permissionsOf (Device laptop Bookkeeper)), (at Allowance, permissionsOf Waiver)]
                        [enrolling Nothing s]
            for_ newcomers \s ->
                judging Map.empty optional [lowered, bookkeeper s] `shouldReturn` [(1, Refused), (2, In)]

        it "復旧コードがなければ、後継のコードを登録することも、コードを止めることもできない" $
            for_ [[successor], [Revoke (at Code)], [enrolling (Just (at Code)) RecoveryKey]] \controls ->
                for_ [approved 1 0 controls, from Phone [Allowance] 1 0 controls] \c ->
                    judging Map.empty optional [c] `shouldReturn` [(1, Refused)]

        it "承認が任意でも、復旧コードかパスキーなしには、端末も利用者も登録できない" $
            for_ newcomers \s ->
                judging Map.empty optional [enrols (from Phone [Allowance]) s] `shouldReturn` [(1, Refused)]

        it "承認が任意なら、復旧コードで、端末も利用者も登録できる。ふつうの記帳には何も要らない" do
            for_ [Device theirs Owner, Device theirs Viewer, Person (type' 13) Person.Owner] \s ->
                judging Map.empty optional [withCode 1 0 [enrolling Nothing s]] `shouldReturn` [(1, In)]
            judging Map.empty optional [entry 1 0 (at Laptop) laptop] `shouldReturn` [(1, In)]

        it "パスキーのない二台が、復旧コードで並行して登録したら、二度の使用として人が選ぶ" do
            let
                both =
                    [ withCode 1 0 [enrolling Nothing (Device (type' 21) Bookkeeper)]
                    , withCode 2 0 [enrolling Nothing (Device (type' 22) Bookkeeper)]
                    ]
            contested (arriving Map.empty optional both)
                `shouldBe` Map.singleton (at Code) (Set.fromList (map sampleId [1, 2]))

    describe "招待" do
        let
            inviting = approved 1 0 [enrolling Nothing (Invitation bob (type' 60))]
            invited = Principal (sampleId 1) 0
            joiningAs who i parent name =
                written
                    i
                    parent
                    (at Laptop)
                    [invited]
                    [(at Laptop, permissionsOf (subject Laptop)), (invited, permissionsOf (Invitation bob (type' 60)))]
                    [Revoke invited, enrolling Nothing (Passkey who (keyNamed name))]
            joining = joiningAs bob
            withdrawing i parent = approved i parent [Revoke invited]
        it "AU9 招待された利用者にだけ、招待の鍵の署名があるときだけ、パスキーを足せる" do
            judging Map.empty required' [inviting, joining 2 1 "new"] `shouldReturn` [(1, In), (2, In)]
            judging Map.empty required' [inviting, joiningAs alice 2 1 "new"]
                `shouldReturn` [(1, In), (2, Refused)]
            let
                Footprint i shape = joining 2 1 "new"
                unsigned = case shape of
                    Events parent signed controls ->
                        Events parent signed {cosigners = Set.delete invited (cosigners signed)} controls
                    _ -> shape
            judging Map.empty required' [inviting, Footprint i unsigned] `shouldReturn` [(1, In), (2, Refused)]

        it "AU9 取り消した招待は使えない。取り消しを知らないふりをしても、誰も受け取っていなければ除外する" do
            judging Map.empty required' [inviting, withdrawing 2 1, joining 3 2 "new"]
                `shouldReturn` [(1, In), (2, In), (3, Refused)]
            judging Map.empty required' [inviting, withdrawing 2 1, joining 3 1 "new"]
                `shouldReturn` [(1, In), (2, In), (3, Beyond)]

        it "AU9 招待を取り消せるのは、承認した管理する者と、招待そのものだけ" do
            let
                alone at' who = from at' who 2 1 [Revoke invited]
            judging Map.empty required' [inviting, alone Phone [Alice, AliceKey]]
                `shouldReturn` [(1, In), (2, In)]
            judging Map.empty required' [inviting, alone Phone []] `shouldReturn` [(1, In), (2, Refused)]
            judging Map.empty required' [inviting, alone Laptop []] `shouldReturn` [(1, In), (2, Refused)]

        it "AU9 漏れた招待で足されたパスキーは、招待を取り消せば、承認にも使えない" do
            let
                stolen = Principal (sampleId 3) 1
                approving =
                    written
                        4
                        3
                        (at Laptop)
                        [stolen]
                        [ (at Laptop, permissionsOf (subject Laptop))
                        , (at Bob, permissionsOf (subject Bob))
                        , (stolen, permissionsOf (Passkey bob (keyNamed "new")))
                        ]
                        []
            judging Map.empty required' [inviting, joining 3 1 "new", approving]
                `shouldReturn` [(1, In), (3, In), (4, In)]
            judging Map.empty required' [inviting, withdrawing 2 1, joining 3 1 "new", approving]
                `shouldReturn` [(1, In), (2, In), (3, Beyond), (4, Beyond)]

        it "一つの招待が並行して二度使われたら、ほかの端末が裏書きした方だけが入る" do
            let
                first = joining 2 1 "a"
                second = joining 3 1 "b"
                onto i parent = approved i parent []
            judging Map.empty required' [inviting, first, second]
                `shouldReturn` [(1, In), (2, Beyond), (3, Beyond)]
            judging Map.empty required' [inviting, first, second, onto 4 2]
                `shouldReturn` [(1, In), (2, In), (3, Beyond), (4, In)]
            judging Map.empty required' [inviting, first, second, onto 4 2, onto 5 3]
                `shouldReturn` [(1, In), (2, In), (3, In), (4, In), (5, In)]

        it "どちらにも裏書きがなければ、Owner の端末が、本人の分岐の先端に書いて救う" do
            let
                mine = joining 2 1 "a"
                stranger = joining 3 1 "b"
                followingWith i parent joined name =
                    written
                        i
                        parent
                        (at Laptop)
                        [Principal (sampleId joined) 1]
                        [ (at Laptop, permissionsOf (subject Laptop))
                        , (at Bob, permissionsOf (subject Bob))
                        , (Principal (sampleId joined) 1, permissionsOf (Passkey bob (keyNamed name)))
                        ]
                        []
                after' = followingWith 4 2 2 "a"
                both = [inviting, mine, stranger, after']
                merged = Footprint (sampleId 5) (Merge (Set.fromList (map sampleId [3, 4])))
                outside = [(1, In), (2, Beyond), (3, Beyond), (4, Beyond)]
            judging Map.empty required' both `shouldReturn` outside
            -- 続きの記録まで戻り、もう一方は、続きを書いても外れたまま
            judging Map.empty required' (both <> [approved 5 4 [], followingWith 6 3 3 "b"])
                `shouldReturn` [(1, In), (2, In), (3, Beyond), (4, In), (5, In), (6, Beyond)]
            -- 自動の統合も、使った端末自身の承認付きの記録も、裏書きにならない。後者は、それ自身が入るだけである
            judging Map.empty required' (both <> [merged]) `shouldReturn` (outside <> [(5, Beyond)])
            judging Map.empty required' (both <> [from Laptop [Alice, AliceKey] 5 4 []])
                `shouldReturn` (outside <> [(5, In)])

    describe "利用者と端末" do
        let
            retired = approved 1 0 [Revoke (at Bob), Revoke (at BobKey)]
            naming i parent =
                written
                    i
                    parent
                    (at Laptop)
                    []
                    [(at Laptop, permissionsOf (subject Laptop)), (at Bob, Set.empty)]
                    []
        it "外した利用者の名前では、その端末からも記録できない。端末だけの記録は残る" $
            judging Map.empty required' [retired, naming 2 1, naming 3 0, entry 4 1 (at Laptop) laptop]
                `shouldReturn` [(1, In), (2, Refused), (3, Beyond), (4, In)]

        it "AU12 ほかの利用者のパスキーで、承認した人を取り違えさせられない" do
            judging Map.empty required' [from Laptop [Bob, BobKey] 1 0 []] `shouldReturn` [(1, In)]
            for_
                [from Laptop [Bob] 1 0 [], from Laptop [Bob, AliceKey] 1 0 [], from Laptop [Alice, BobKey] 1 0 []]
                \c ->
                    judging Map.empty required' [c] `shouldReturn` [(1, Refused)]

        it "AU12 サインインは、始めた端末でだけ使える" do
            let
                signedIn = from Laptop [Bob, BobKey] 1 0 [enrolling Nothing (Session bob laptop (type' 70))]
                session = (Principal (sampleId 1) 0, permissionsOf (Session bob laptop (type' 70)))
                using k =
                    written
                        2
                        1
                        (at k)
                        []
                        [(at k, permissionsOf (subject k)), (at Bob, permissionsOf (subject Bob)), session]
                        []
            judging Map.empty required' [signedIn, using Laptop] `shouldReturn` [(1, In), (2, In)]
            judging Map.empty required' [signedIn, using Phone] `shouldReturn` [(1, In), (2, Refused)]
    where
        isAgreed e = case reading e of
            Agreed _ _ -> True
            Conflicted _ -> False
