-- | 誰が誰を登録・失効・縮小してよいか（eyrie の設計書 8.11）。主体の名前は番号で表す。
module Domain.AuthoritySpec (spec) where

import Data.ByteString (ByteString)
import Data.Foldable (for_)
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Actor.Registry (ActorId, CredentialId)
import Domain.Authority
import Domain.Authority.Key (mkRecordKeyName)
import Domain.Membership (MemberRole (..), PeerId)
import Support.Fixtures (assured, mkId)

import Domain.Actor.Registry qualified as Person


phone, laptop, thief :: PeerId
phone = mkId 1
laptop = mkId 2
thief = mkId 9


alice, bob :: ActorId
alice = mkId 11
bob = mkId 12


aliceKey, bobKey, newKey, otherKey :: CredentialId
aliceKey = keyNamed "alice"
bobKey = keyNamed "bob"
newKey = keyNamed "new"
otherKey = keyNamed "other"


keyNamed :: ByteString -> CredentialId
keyNamed = assured . Person.mkCredentialId


-- | 1 が Owner の端末、2 が記帳係の端末、3・4 が alice（Owner）と bob、5・6 がそのパスキー、7 が復旧の鍵、8 が許し。
withWaiver, approving :: Standing Int
withWaiver = standing (zip [1 ..] everyone)
approving = standing (zip [1 ..] (filter (/= Waiver) everyone))


everyone :: [Subject]
everyone =
    [ Device phone Owner
    , Device laptop Bookkeeper
    , Person alice Person.Owner
    , Person bob Person.Member
    , Passkey alice aliceKey
    , Passkey bob bobKey
    , RecoveryKey
    , Waiver
    ]


standing :: [(Int, Subject)] -> Standing Int
standing subjects = Standing all' all'
    where
        all' = Map.fromList (map (fmap permissionsOf) subjects)


-- | 主体を挙げて、その権限をすべて使う。
using :: [(Int, Subject)] -> Uses Int
using = Map.fromList . map (fmap permissionsOf)


owner, bookkeeper, aliceApproves, bobApproves, waived, recovering :: [(Int, Subject)]
owner = [(1, Device phone Owner)]
bookkeeper = [(2, Device laptop Bookkeeper)]
aliceApproves = [(3, Person alice Person.Owner), (5, Passkey alice aliceKey)]
bobApproves = [(4, Person bob Person.Member), (6, Passkey bob bobKey)]
waived = [(8, Waiver)]
recovering = [(7, RecoveryKey)]


enrolling :: Subject -> Change Int
enrolling s = Enrolling (permissionsOf s) Nothing (proofOf s)


handing :: [Int] -> Change Int
handing = HandingKey (assured (mkRecordKeyName (BS.replicate 16 1))) . Set.fromList . map Already


spec :: Spec
spec = describe "Domain.Authority" do
    describe "主体と権限" do
        it "主体から権限を、権限からちょうどその主体を求められる" $
            for_
                ( Invitation bob (mkId 60)
                    : Session alice phone (mkId 70)
                    : Device phone Viewer
                    : Person bob Person.Owner
                    : everyone
                )
                \s ->
                    subjectOf (permissionsOf s) `shouldBe` Just s

        it "決まった組でない権限の集まりは、どの主体でもない" $
            for_
                [ []
                , [Write, Manage]
                , [DeviceOf phone, Manage]
                , [DeviceOf phone, Write, Approve]
                , [DeviceOf phone, DeviceOf laptop, Write]
                , [PasskeyOf alice aliceKey, Approve]
                , [Recovery, Unattended]
                , [Unattended, Manage]
                ]
                \permissions -> subjectOf (Set.fromList permissions) `shouldBe` Nothing

    describe "本人の確認" do
        it "名乗っただけの利用者と、別の利用者のパスキーでは、利用者の権限を使えない" do
            isEachAuthenticated (using (owner <> [(3, Person alice Person.Owner)])) `shouldBe` False
            isEachAuthenticated (using (owner <> [(3, Person alice Person.Owner), (6, Passkey bob bobKey)]))
                `shouldBe` False
            isEachAuthenticated (using (owner <> aliceApproves)) `shouldBe` True

        it "サインインは、始めた端末でだけ使える" do
            let
                signedIn = [(4, Person bob Person.Member), (9, Session bob phone (mkId 70))]
            isEachAuthenticated (using (owner <> signedIn)) `shouldBe` True
            isEachAuthenticated (using (bookkeeper <> signedIn)) `shouldBe` False
            authenticatedIn (using (owner <> signedIn)) `shouldBe` Set.singleton bob

        it "承認の権限は、誰のものかを示さずには使えない" $
            isEachAuthenticated (Map.fromList [(3 :: Int, Set.singleton Approve)]) `shouldBe` False

        it "ほかの権限が足りていても、本人と確かめていない利用者の権限を使っていれば、何も変えられない" do
            allows withWaiver (owner <> waived) (Revoking 2) `shouldBe` True
            allows
                withWaiver
                (owner <> waived <> [(4, Person bob Person.Member)])
                (Revoking 2)
                `shouldBe` False

    describe "MB2 AU5 登録" do
        it "FR-MEM-004 鍵は、端末を管理できる者だけが渡せる" do
            for_ [owner <> waived, owner <> aliceApproves, recovering] \with ->
                (with, allows withWaiver with (handing [1, 2, 7])) `shouldBe` (with, True)
            for_ [owner, bookkeeper <> waived, bookkeeper <> aliceApproves, waived, aliceApproves] \with ->
                (with, allows withWaiver with (handing [1, 2, 7])) `shouldBe` (with, False)

        it "FR-MEM-004 鍵は、有効な端末と復旧の鍵にだけ渡せる" do
            let
                gone = withWaiver {active = Map.delete 2 (active withWaiver)}
            for_ [[2], [1, 2, 7], [99]] \to ->
                (to, allows gone (owner <> aliceApproves) (handing to)) `shouldBe` (to, False)
            for_ [3, 5, 8] \p ->
                (p, allows withWaiver (owner <> aliceApproves) (handing [1, 7, p])) `shouldBe` (p, False)

        it "端末は、Owner の端末が、承認を添えて登録する。許しでは代えられない" do
            allows approving (owner <> aliceApproves) (enrolling (Device thief Viewer)) `shouldBe` True
            for_ [owner, owner <> waived, bookkeeper <> aliceApproves, owner <> bobApproves] \with ->
                allows withWaiver with (enrolling (Device thief Viewer)) `shouldBe` False

        it "登録と役割の引き上げは、許しだけでは、どの端末からもできない。Owner の承認か、復旧の鍵が要る" $
            for_ registrations \change -> do
                for_ [owner <> waived, bookkeeper <> waived, waived] \with ->
                    (change, allows withWaiver with change) `shouldBe` (change, False)
                for_ [owner <> aliceApproves, recovering] \with ->
                    (change, allows withWaiver with change) `shouldBe` (change, True)

        it "許しを足せるのは、Owner の承認だけ" do
            allows approving (owner <> aliceApproves) (enrolling Waiver) `shouldBe` True
            for_ [owner <> waived, recovering] \with ->
                allows withWaiver with (enrolling Waiver) `shouldBe` False

        it "許しだけでは、Owner でない端末は、利用者もパスキーも方針も止められない" $
            for_ stopsOfPeople \change -> do
                (change, allows withWaiver (bookkeeper <> waived) change) `shouldBe` (change, False)
                (change, allows withWaiver (owner <> waived) change) `shouldBe` (change, True)

        it "AU13 許しや復旧の鍵では、Owner でない利用者の二つ目のパスキーを足せない。引き継ぎと偽っても同じ" do
            let
                another old = Enrolling (permissionsOf (Passkey alice newKey)) old SignsFromEnrolment
            allows withWaiver (owner <> waived) (another Nothing) `shouldBe` False
            allows withWaiver (owner <> waived) (another (Just 5)) `shouldBe` False
            allows withWaiver recovering (enrolling (Passkey bob newKey)) `shouldBe` False
            allows withWaiver (owner <> aliceApproves) (another Nothing) `shouldBe` True
            allows approving (owner <> bobApproves) (enrolling (Passkey bob newKey)) `shouldBe` True
            allows approving (owner <> bobApproves) (another Nothing) `shouldBe` False

        it "AU12 主体の種類ごとに決まった確かめ方でしか、登録できない。パスキーは、登録されるときにも署名する" $
            for_ [Device thief Viewer, Person (mkId 13) Person.Member, Waiver, Passkey alice newKey] \s ->
                for_ [minBound ..] \proof ->
                    ( s
                    , proof
                    , allows withWaiver (owner <> aliceApproves <> waived) (Enrolling (permissionsOf s) Nothing proof)
                    )
                        `shouldBe` (s, proof, proof == proofOf s)

        it "決まった組でない権限は、誰も与えられない" $
            allows
                withWaiver
                (owner <> aliceApproves <> waived)
                (Enrolling (Set.fromList [DeviceOf thief, Write, Approve]) Nothing SignsWhenUsed)
                `shouldBe` False

        it "同じ利用者を、別の役割でもう一度登録できない" $
            allows approving (owner <> aliceApproves) (enrolling (Person bob Person.Owner)) `shouldBe` False

        it "引き継げるのは、同じ端末か、同じ利用者だけ" do
            let
                heir old s = Enrolling (permissionsOf s) (Just old) (proofOf s)
                with = owner <> aliceApproves
            allows approving with (heir 2 (Device laptop Owner)) `shouldBe` True
            allows approving with (heir 4 (Person bob Person.Owner)) `shouldBe` True
            allows approving with (heir 2 (Device thief Owner)) `shouldBe` False
            allows approving with (heir 4 (Person alice Person.Owner)) `shouldBe` False

        it "AU12 サインインは、本人のパスキーと、書いた端末がそろわなければ始められない" do
            let
                bobOn d = enrolling (Session bob d (mkId 70))
            allows approving (owner <> bobApproves) (bobOn phone) `shouldBe` True
            allows approving (owner <> bobApproves) (bobOn laptop) `shouldBe` False
            allows approving (owner <> aliceApproves) (bobOn phone) `shouldBe` False
            allows approving (owner <> [(4, Person bob Person.Member)]) (bobOn phone) `shouldBe` False

        it "AU12 誰かが一度でも登録したパスキーは、停止した後でも、ほかの人にも同じ人にも登録できない" do
            let
                stopped = approving {active = Map.delete 6 (active approving)}
            for_ [alice, bob] \who -> do
                allows approving (owner <> aliceApproves) (enrolling (Passkey who bobKey)) `shouldBe` False
                allows stopped (owner <> aliceApproves) (enrolling (Passkey who bobKey)) `shouldBe` False
                allows stopped (owner <> aliceApproves) (enrolling (Passkey who otherKey)) `shouldBe` True

        it "AU9 AU10 別の番号の招待や、別の端末のサインインでは、止められない" do
            let
                with i s now =
                    now {
                        active = Map.insert i (permissionsOf s) (active now)
                        , enrolled = Map.insert i (permissionsOf s) (enrolled now)
                        }
                both = with 9 (Invitation bob (mkId 60)) (with 10 (Session bob laptop (mkId 70)) approving)
            allows both (bookkeeper <> [(11, Invitation bob (mkId 61))]) (Revoking 9) `shouldBe` False
            allows both owner (Revoking 10) `shouldBe` False
            allows both bookkeeper (Revoking 10) `shouldBe` True

    describe "AU9 招待" do
        let
            invited =
                Standing
                    (Map.insert 9 (permissionsOf (Invitation bob (mkId 60))) noKey)
                    (Map.insert 9 (permissionsOf (Invitation bob (mkId 60))) noKey)
            noKey = Map.delete 6 (active withWaiver)
            joining = [(9, Invitation bob (mkId 60))]
        it "招待は、Owner の承認か本人の承認で出す。復旧コードで出せるのは、承認が任意で、パスキーのない利用者にだけ" do
            allows withWaiver (owner <> aliceApproves) (enrolling (Invitation bob (mkId 60))) `shouldBe` True
            allows withWaiver (owner <> bobApproves) (enrolling (Invitation bob (mkId 60))) `shouldBe` True
            allows withWaiver (owner <> bobApproves) (enrolling (Invitation alice (mkId 60))) `shouldBe` False
            allows withWaiver recovering (enrolling (Invitation bob (mkId 60))) `shouldBe` False
            allows
                (standing (filter ((/= 6) . fst) (zip [1 ..] everyone)))
                recovering
                (enrolling (Invitation bob (mkId 60)))
                `shouldBe` True
            allows withWaiver (owner <> waived) (enrolling (Invitation bob (mkId 60))) `shouldBe` False

        it "招待でできるのは、招かれた利用者のパスキーを足すことと、その招待を終わらせることだけ" do
            allows invited (bookkeeper <> joining) (enrolling (Passkey bob newKey)) `shouldBe` True
            allows invited (bookkeeper <> joining) (Revoking 9) `shouldBe` True
            for_
                [ enrolling (Passkey alice newKey)
                , enrolling (Person (mkId 13) Person.Member)
                , enrolling (Person bob Person.Owner)
                , Enrolling (permissionsOf (Person bob Person.Owner)) (Just 4) Keyless
                , enrolling (Device thief Viewer)
                , enrolling (Invitation bob (mkId 60))
                , Revoking 4
                , handing [1, 7]
                ]
                \change ->
                    (change, allows invited (bookkeeper <> joining) change) `shouldBe` (change, False)

        it "招待を取り消せるのは、管理できる者と、招待そのものだけ" do
            for_ [owner <> waived, owner <> aliceApproves] \with ->
                allows invited with (Revoking 9) `shouldBe` True
            for_ [bookkeeper, bookkeeper <> waived, owner] \with ->
                allows invited with (Revoking 9) `shouldBe` False

        it "招いた利用者を外していれば、招待は使えない" $
            allows
                invited {active = Map.delete 4 (active invited)}
                (bookkeeper <> joining)
                (enrolling (Passkey bob newKey))
                `shouldBe` False

    describe "復旧の鍵" do
        it "利用者の登録と一つ目のパスキーを、一つの記録でまとめて行える。外した利用者には足せない" do
            allows withWaiver recovering (enrolling (Passkey (mkId 13) otherKey)) `shouldBe` True
            allows withWaiver (owner <> aliceApproves) (enrolling (Passkey (mkId 13) otherKey)) `shouldBe` True
            allows
                (withWaiver {active = Map.delete 4 (Map.delete 6 (active withWaiver))})
                recovering
                (enrolling (Passkey bob newKey))
                `shouldBe` False

        it "FR-MEM-003 端末を登録し、失効させ、Owner のパスキーを作り直せる" $
            for_
                [ enrolling (Device thief Owner)
                , Revoking 1
                , Revoking 5
                , enrolling (Passkey alice newKey)
                , handing [1, 7]
                ]
                \change ->
                    (change, allows approving recovering change) `shouldBe` (change, True)

        it "AU5 承認が必須なら、Owner でない利用者のパスキーは足せず、利用者も増やせない" $
            for_ [enrolling (Passkey bob newKey), enrolling (Person (mkId 13) Person.Owner)] \change ->
                allows approving recovering change `shouldBe` False

        it "FR-ACT-007 承認が必須で、使える Owner がいないときだけ、復旧の鍵で、一人を Owner にしてパスキーを足せる" do
            let
                carol = Person (mkId 13) Person.Owner
                promoting = Enrolling (permissionsOf (Person bob Person.Owner)) (Just 4) Keyless
                restoring =
                    [enrolling carol, enrolling (Passkey (mkId 13) otherKey), promoting, enrolling (Passkey bob newKey)]
                without ps = approving {active = Map.withoutKeys (active approving) (Set.fromList ps)}
                asMember = approving {active = Map.insert 3 (permissionsOf (Person alice Person.Member)) (active approving)}
            for_ restoring \change -> do
                (change, allows approving recovering change) `shouldBe` (change, False)
                for_ [without [3], without [5], asMember] \ownerless -> do
                    (change, allows ownerless recovering change) `shouldBe` (change, True)
                    (change, allows ownerless owner change) `shouldBe` (change, False)
            for_
                [enrolling (Person (mkId 13) Person.Member), enrolling (Invitation bob (mkId 60)), enrolling Waiver]
                \change ->
                    (change, allows (without [3]) recovering change) `shouldBe` (change, False)

        it "FR-MEM-003 招待も止められる" do
            let
                invited =
                    approving {
                        active = Map.insert 20 (permissionsOf (Invitation bob (mkId 60))) (active approving)
                        , enrolled = Map.insert 20 (permissionsOf (Invitation bob (mkId 60))) (enrolled approving)
                        }
            allows invited recovering (Revoking 20) `shouldBe` True
            allows invited bookkeeper (Revoking 20) `shouldBe` False

        it "後継は、復旧の鍵だけが、決まった権限で登録できる。止めることは誰にもできない" do
            let
                successor = EnrollingSuccessor (permissionsOf RecoveryKey)
                strong = owner <> aliceApproves <> waived
            allows withWaiver recovering successor `shouldBe` True
            allows withWaiver strong successor `shouldBe` False
            allows withWaiver recovering (EnrollingSuccessor (Set.fromList [Recovery, Write])) `shouldBe` False
            for_ [Revoking 7, Withdrawing 7 (Set.singleton Recovery), enrolling RecoveryKey] \change ->
                allows withWaiver (strong <> recovering) change `shouldBe` False

        it "承認が任意なら、利用者の一つ目のパスキーを足せる" do
            let
                noKeyYet = standing (filter ((/= 6) . fst) (zip [1 ..] everyone))
            allows noKeyYet recovering (enrolling (Passkey bob newKey)) `shouldBe` True
            allows noKeyYet (owner <> waived) (enrolling (Passkey bob newKey)) `shouldBe` False

    describe "失効と縮小" do
        it "縮小は、同じ主体の、下の役割にだけ" do
            let
                taking p = Withdrawing p . Set.fromList
                with = owner <> aliceApproves
            allows approving with (taking 1 [Manage]) `shouldBe` True
            allows approving with (taking 1 [Write, Manage]) `shouldBe` True
            for_
                [ taking 1 [Write]
                , taking 1 [DeviceOf phone]
                , taking 1 []
                , taking 2 [Manage]
                , taking 5 [PasskeyOf alice aliceKey]
                ]
                \change ->
                    (change, allows approving with change) `shouldBe` (change, False)

        it "AU2 承認が必須の間は、パスキーを持つ最後の Owner を、止めることも、パスキーを取り上げることもできない" do
            let
                with = owner <> aliceApproves
            for_ [Revoking 3, Revoking 5, Withdrawing 3 (Set.singleton Approve)] \change -> do
                allows approving with change `shouldBe` False
                allows withWaiver (with <> waived) change `shouldBe` True

        it "許しは、パスキーを持つ Owner がいるときだけ外せる" do
            allows withWaiver (owner <> aliceApproves) (Revoking 8) `shouldBe` True
            allows
                (standing [(1, Device phone Owner), (3, Person alice Person.Owner), (8, Waiver)])
                (owner <> waived)
                (Revoking 8)
                `shouldBe` False
    where
        allows :: Standing Int -> [(Int, Subject)] -> Change Int -> Bool
        allows at with = mayChange at (using with)
        registrations =
            [ enrolling (Device thief Owner)
            , enrolling (Device thief Viewer)
            , enrolling (Person (mkId 13) Person.Owner)
            , enrolling (Person (mkId 13) Person.Member)
            , Enrolling (permissionsOf (Device laptop Owner)) (Just 2) SignsWhenUsed
            , Enrolling (permissionsOf (Person bob Person.Owner)) (Just 4) Keyless
            ]
        stopsOfPeople =
            [ Revoking 4
            , Revoking 6
            , Withdrawing 3 (Set.singleton Approve)
            , Revoking 8
            ]
