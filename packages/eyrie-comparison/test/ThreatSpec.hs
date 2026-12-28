{- | 盗まれた端末・漏れた復旧コード・なりすましを、OWL の権限の規則（"Domain.Authority"）を渡した eyrie で試す（eyrie の設計書 8.11）。

並行する記録は、届く順をすべて並べ替えても同じ答えになることを確かめる。署名そのものの検査は、eyrie の @ImpostorSpec@ で試す。
-}
module ThreatSpec (spec) where

import Data.Foldable (for_, toList)
import Data.List (permutations)
import Domain.Authority hiding (Change, Standing (..))
import Domain.Membership (MemberRole (..))
import Eyrie
import Eyrie.Testing.Scenario (sampleId, sampleKey)
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Domain.Actor.Registry qualified as Person

import Threats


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

        it "FR-MEM-003 失効の外の登録は、記帳係が記録を積んでも残らず、Owner が承認した記録だけが残す" do
            let
                stopping = approved 1 0 [Revoke (at Laptop)]
                adding = from Laptop [Alice, AliceKey] 2 0 [enrolling Nothing (Device theirs Bookkeeper)]
                verdictsWith more = lookup 2 <$> judging Map.empty required' [stopping, adding, more]
            verdictsWith (entry 3 2 (at Phone) phone) `shouldReturn` Just Beyond
            verdictsWith (approved 3 2 []) `shouldReturn` Just In
            verdictsWith (withCode 3 2 []) `shouldReturn` Just In

        it "FR-ACT-005 承認なしの解決は、許しがあるときだけ受け入れる" do
            let
                apart = [entry 1 0 (at Phone) phone, entry 2 0 (at Laptop) laptop]
                solving who =
                    case from Laptop who 3 1 [] of
                        Footprint i shape ->
                            Footprint i case shape of
                                Events _ signed _ ->
                                    Resolution (Set.fromList (map sampleId [1, 2])) (Set.singleton (sampleId 2)) signed
                                _ -> shape
                solved required who = lookup 3 <$> judging Map.empty required (apart <> [solving who])
            solved required' [Bob, BobKey] `shouldReturn` Just In
            solved required' [] `shouldReturn` Just Refused
            solved optional [] `shouldReturn` Just Refused
            solved optional [Allowance] `shouldReturn` Just In

        it "FR-ACT-005 承認を必須にする切替と並行して、許しに頼った記録は、裏書きか承認があるまで受け入れない" do
            let
                switching = approved 1 0 [Revoke (at Allowance)]
                relying = from Laptop [Allowance] 2 0 []
                verdictsOf more = lookup 2 <$> judging Map.empty optional (switching : more)
            verdictsOf [relying] `shouldReturn` Just Beyond
            -- 普通の記帳と、承認を付けた記録は、そのまま統合する
            verdictsOf [entry 2 0 (at Laptop) laptop] `shouldReturn` Just In
            verdictsOf [from Laptop [Bob, BobKey] 2 0 []] `shouldReturn` Just In
            verdictsOf [relying, entry 3 2 (at Phone) phone] `shouldReturn` Just In
            -- 切り替えた者が知っていた記録は残る
            judging Map.empty optional [relying, approved 1 2 [Revoke (at Allowance)]]
                `shouldReturn` [(1, In), (2, In)]

        it "FR-MEM-004 失効した端末が出した招待は、失効を知らない端末で使っても、裏書きがあるまで受け入れない" do
            let
                invitation = Invitation bob (type' 60)
                inviting = from Laptop [Alice, AliceKey] 1 0 [enrolling Nothing invitation]
                revoking' more = approved 2 1 (Revoke (at Laptop) : more)
                using =
                    written
                        3
                        1
                        (at Phone)
                        [Principal (sampleId 1) 0]
                        [ (at Phone, permissionsOf (subject Phone))
                        , (Principal (sampleId 1) 0, permissionsOf invitation)
                        ]
                        [Revoke (Principal (sampleId 1) 0), enrolling Nothing (Passkey bob (keyNamed "x"))]
            -- 招待も一緒に止めなければ、そのまま通る
            judging Map.empty required' [inviting, revoking' [], using]
                `shouldReturn` [(1, In), (2, In), (3, In)]
            judging Map.empty required' [inviting, revoking' [Revoke (Principal (sampleId 1) 0)], using]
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

        it "FR-ACT-007 Owner が互いを知らずにいなくなったら、一人を戻せる。いなくなったと知らずには、戻せない" do
            let
                carol = type' 13
                carolKey = Passkey carol (keyNamed "carol")
                second = approved 1 0 [enrolling Nothing (Person carol Person.Owner), enrolling Nothing carolKey]
                byCarol =
                    written
                        3
                        1
                        (at Phone)
                        [Principal (sampleId 1) 1]
                        [ (at Phone, permissionsOf (subject Phone))
                        , (Principal (sampleId 1) 0, permissionsOf (Person carol Person.Owner))
                        , (Principal (sampleId 1) 1, permissionsOf carolKey)
                        ]
                        [Revoke (at AliceKey)]
                demoted = approved 2 1 [Withdraw (Principal (sampleId 1) 0) (Set.singleton Approve)]
                united = Footprint (sampleId 4) (Merge (Set.fromList (map sampleId [2, 3])))
                restored parent =
                    withCode
                        5
                        parent
                        [ enrolling (Just (at Bob)) (Person bob Person.Owner)
                        , enrolling Nothing (Passkey bob (keyNamed "new"))
                        ]
                gone = [second, demoted, byCarol, united]
            -- 互いの権限を止めた二つの記録は、それだけでは境界の外にある。その上に書いた復旧が、裏書きになる
            judging Map.empty required' (gone <> [restored 4])
                `shouldReturn` [(1, In), (2, In), (3, In), (4, In), (5, In)]
            for_ [0, 1, 2, 3] \parent ->
                judging Map.empty required' (gone <> [restored parent])
                    `shouldReturn` [(1, In), (2, Beyond), (3, Beyond), (4, Beyond), (5, Refused)]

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

        it "FR-MEM-003 二度使われた招待は、記帳を積んだだけでは、どちらも裏書きされない" do
            let
                both = [inviting, joining 2 1 "a", joining 3 1 "b"]
                outside = [(1, In), (2, Beyond), (3, Beyond)]
            for_ [entry 4 2 (at Phone) phone, from Phone [] 4 2 [], from Phone [Bob, BobKey] 4 2 []] \onto ->
                judging Map.empty required' (both <> [onto]) `shouldReturn` (outside <> [(4, In)])
            judging Map.empty required' (both <> [approved 4 2 []])
                `shouldReturn` [(1, In), (2, In), (3, Beyond), (4, In)]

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
            -- Owner の端末が確かめたと書いても、本人の分岐の上でなければ、裏書きにならない
            judging Map.empty required' (both <> [approved 5 1 []]) `shouldReturn` (outside <> [(5, In)])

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
