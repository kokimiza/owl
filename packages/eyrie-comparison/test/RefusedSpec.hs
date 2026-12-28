{- | 規則に断られた記録から、権限だけを抜き取れないこと（eyrie の設計書 8.11、FR-EYR-144・145）。

権限を広げる操作は、採用されて初めて効く。狭める操作は、断られても効く。
-}
module RefusedSpec (spec) where

import Data.Foldable (for_)
import Domain.Authority hiding (Standing (..))
import Domain.Authority.Carried
import Domain.Membership (MemberRole (..))
import Eyrie
import Eyrie.Testing.Scenario (sampleId, sampleKey)
import Infrastructure.Lineage.Ruling
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Domain.Actor.Registry qualified as Person
import Domain.Authority qualified as Owl

import Threats


-- | そのコミットの後の様子を、規則に渡す形にしたもの。
basisIn :: Evaluated -> Int -> Basis Principal
basisIn e n =
    Basis
        (standingFrom id at')
        (lingeringPrincipals at')
        Map.empty
        Nothing
        Map.empty
        Map.empty
        Map.empty
    where
        at' = foldMap id (authorityOf e (sampleId n))


spec :: Spec
spec = describe "8.11 断られた記録からの権限の抜き取り" do
    let
        first' = Set.singleton 1
        smuggled n = Principal (sampleId 1) n
        enrolled' = approved 1 0 [enrolling Nothing (Device theirs Owner)]
        standsIn e n p =
            ( Map.member p (Owl.active (standing (basisIn e n)))
            , Map.member p (lingering (basisIn e n))
            )
    describe "端末" do
        it "採用された登録なら、書けて、記録の鍵も受け取る（比べるため）" do
            judging Map.empty required' [enrolled', entry 2 1 (smuggled 0) theirs]
                `shouldReturn` [(1, In), (2, In)]
            audience (basisIn (arriving Map.empty required' [enrolled']) 1) []
                `shouldSatisfy` Set.member (Already (smuggled 0))

        it "FR-MEM-004 書けず、鍵の渡し先にも、有効な端末の一覧にも入らない" do
            judgingBut first' Map.empty required' [enrolled', entry 2 1 (smuggled 0) theirs]
                `shouldReturn` [(1, Refused), (2, Refused)]
            let
                e = arrivingBut first' Map.empty required' [enrolled']
            audience (basisIn e 1) [] `shouldBe` Set.fromList (map (Already . at) [Phone, Laptop, Code])
            standsIn e 1 (smuggled 0) `shouldBe` (False, True)

        it "FR-MEM-004 渡す操作を書いても、その記録が採用されない" do
            let
                handing to = approved 2 1 [Entrust (sampleKey 2) (Set.fromList (map Enrolled to))]
            judgingBut first' Map.empty required' [enrolled', handing [at Phone, at Laptop]]
                `shouldReturn` [(1, Refused), (2, In)]
            judgingBut first' Map.empty required' [enrolled', handing [at Phone, at Laptop, smuggled 0]]
                `shouldReturn` [(1, Refused), (2, Refused)]

        it "失効させれば、残らない" do
            let
                stopping = approved 2 1 [Revoke (smuggled 0)]
            judgingBut first' Map.empty required' [enrolled', stopping] `shouldReturn` [(1, Refused), (2, In)]
            standsIn (arrivingBut first' Map.empty required' [enrolled', stopping]) 2 (smuggled 0)
                `shouldBe` (False, False)

    describe "ほかの主体" do
        it "許しに頼る端末の失効は、断り、効きもしない" do
            let
                waiving = approved 1 0 [enrolling Nothing Waiver]
                relying =
                    written
                        2
                        1
                        (at Phone)
                        []
                        [(at Phone, permissionsOf (subject Phone)), (smuggled 0, permissionsOf Waiver)]
                        [Revoke (at Laptop)]
                e = arrivingBut first' Map.empty required' [waiving, relying]
            judging Map.empty required' [waiving, relying] `shouldReturn` [(1, In), (2, In)]
            judgingBut first' Map.empty required' [waiving, relying] `shouldReturn` [(1, Refused), (2, Refused)]
            standsIn e 1 (smuggled 0) `shouldBe` (False, True)
            any (Set.member Unattended) (Owl.active (standing (basisIn e 1))) `shouldBe` False
            standsIn e 2 (at Laptop) `shouldBe` (True, False)

        it "パスキー・招待・サインインに頼る記録も断る" do
            let
                using s more =
                    written
                        2
                        1
                        (at Laptop)
                        [smuggled 0 | holdsKey s]
                        ((at Laptop, permissionsOf (subject Laptop)) : (smuggled 0, permissionsOf s) : more)
                bobToo = (at Bob, permissionsOf (subject Bob))
                cases =
                    [ (approved 1 0 [enrolling Nothing passkey], using passkey [bobToo] [])
                    ,
                        ( approved 1 0 [enrolling Nothing invitation]
                        , using invitation [] [Revoke (smuggled 0), enrolling Nothing (Passkey bob (keyNamed "x"))]
                        )
                    , (from Laptop [Bob, BobKey] 1 0 [enrolling Nothing session], using session [bobToo] [])
                    ]
                passkey = Passkey bob (keyNamed "new")
                invitation = Invitation bob (type' 60)
                session = Session bob laptop (type' 70)
            for_ cases \(enrols, relying) -> do
                judging Map.empty required' [enrols, relying] `shouldReturn` [(1, In), (2, In)]
                judgingBut first' Map.empty required' [enrols, relying] `shouldReturn` [(1, Refused), (2, Refused)]

        it "Owner の利用者も、有効な Owner に数えない" do
            let
                e =
                    arrivingBut
                        first'
                        Map.empty
                        required'
                        [approved 1 0 [enrolling Nothing (Person (type' 13) Person.Owner)]]
            standsIn e 1 (smuggled 0) `shouldBe` (False, True)

    describe "FR-EYR-146 他人を止める" do
        let
            carol = type' 13
            -- 端末 Laptop から、断られた記録が登録した主体の権限で、Phone を止める
            stopping who uses =
                written
                    2
                    1
                    who
                    [p | (p, _, True) <- uses]
                    [(p, permissionsOf s) | (p, s, _) <- uses]
                    [Revoke (at Phone)]
            known k = (at k, subject k, holdsKey (subject k))
            new n s = (smuggled n, s, holdsKey s)
            key = Passkey alice (keyNamed "new")
            hers = Passkey carol (keyNamed "carol")
            owner = Person carol Person.Owner
            cases =
                [
                    ( "端末"
                    , approved 1 0 [enrolling Nothing (Device theirs Owner)]
                    , stopping (smuggled 0) [new 0 (Device theirs Owner), known Alice, known AliceKey]
                    )
                ,
                    ( "パスキー"
                    , approved 1 0 [enrolling Nothing key]
                    , stopping (at Laptop) [known Laptop, known Alice, new 0 key]
                    )
                , ("許し", approved 1 0 [enrolling Nothing Waiver], stopping (at Laptop) [known Laptop, new 0 Waiver])
                ,
                    ( "Owner の利用者"
                    , approved 1 0 [enrolling Nothing owner, enrolling Nothing hers]
                    , stopping (at Laptop) [known Laptop, new 0 owner, new 1 hers]
                    )
                ]
        for_ cases \(name, enrols, stop) ->
            it (name <> "を経由した失効は、効かない。採用された登録なら効く") do
                let
                    onward = [enrols, stop, entry 3 2 (at Phone) phone]
                judging Map.empty required' onward `shouldReturn` [(1, In), (2, In), (3, Refused)]
                judgingBut first' Map.empty required' onward `shouldReturn` [(1, Refused), (2, Refused), (3, In)]
        it "サインインでは、採用されていても、他人を止められない" do
            let
                session = Session alice laptop (type' 70)
            judging
                Map.empty
                required'
                [ from Laptop [Alice, AliceKey] 1 0 [enrolling Nothing session]
                , stopping (at Laptop) [known Laptop, known Alice, new 0 session]
                , entry 3 2 (at Phone) phone
                ]
                `shouldReturn` [(1, In), (2, Refused), (3, In)]
        it "断られた記録そのものが書いた失効は、書いた者の権限によるので、効き続ける" $
            judgingBut
                first'
                Map.empty
                required'
                [approved 1 0 [Revoke (at Laptop)], entry 2 1 (at Laptop) laptop, entry 3 1 (at Phone) phone]
                `shouldReturn` [(1, Refused), (2, Refused), (3, In)]

    describe "FR-EYR-146 有無を数える判定" do
        let
            carol = type' 13
            herKey = Passkey carol (keyNamed "carol")
            still = approved 3 2 [enrolling Nothing (Device theirs Owner)]
            -- 断られていなければ通る（または断る）ことと、断られていれば逆になることを、並べて確かめる
            flips enrols more adopted refused = do
                judging Map.empty required' (enrols : more) `shouldReturn` ((1, In) : adopted)
                judgingBut first' Map.empty required' (enrols : more) `shouldReturn` ((1, Refused) : refused)
        it "Owner が残るかに、断られた Owner を数えない。最後の Owner は外せない" $
            flips
                (approved 1 0 [enrolling Nothing (Person carol Person.Owner), enrolling Nothing herKey])
                [approved 2 1 [Revoke (at Alice)], still]
                [(2, In), (3, Refused)]
                [(2, Refused), (3, In)]
        it "Owner が要らないかに、断られた許しを数えない" $
            flips
                (approved 1 0 [enrolling Nothing Waiver])
                [approved 2 1 [Revoke (at Alice)], still]
                [(2, In), (3, Refused)]
                [(2, Refused), (3, In)]
        it "登録済みのパスキーに、断られた登録を数えない。同じパスキーを登録し直せる" $
            flips
                (approved 1 0 [enrolling Nothing (Passkey bob (keyNamed "x"))])
                [approved 2 1 [enrolling Nothing (Passkey bob (keyNamed "x"))]]
                [(2, Refused)]
                [(2, In)]
        it "登録済みの利用者に、断られた登録を数えない。同じ利用者を登録し直せる" $
            flips
                (approved 1 0 [enrolling Nothing (Person carol Person.Member)])
                [approved 2 1 [enrolling Nothing (Person carol Person.Member)]]
                [(2, Refused)]
                [(2, In)]
        it "パスキーを持つかに、断られた登録を数えない。復旧の鍵で一つ目を足せる" do
            let
                second = Set.singleton 2
                onward =
                    [ approved 1 0 [enrolling Nothing (Person carol Person.Member)]
                    , approved 2 1 [enrolling Nothing herKey]
                    , withCode 3 2 [enrolling Nothing (Passkey carol (keyNamed "another"))]
                    ]
            judging Map.empty optional onward `shouldReturn` [(1, In), (2, In), (3, Refused)]
            judgingBut second Map.empty optional onward `shouldReturn` [(1, In), (2, Refused), (3, In)]
        it "招待された利用者の有無に、断られた登録を数えない" $
            flips
                ( approved
                    1
                    0
                    [enrolling Nothing (Person carol Person.Member), enrolling Nothing (Invitation carol (type' 60))]
                )
                [ written
                    2
                    1
                    (at Laptop)
                    [smuggled 1]
                    [ (at Laptop, permissionsOf (subject Laptop))
                    , (smuggled 1, permissionsOf (Invitation carol (type' 60)))
                    ]
                    [Revoke (smuggled 1), enrolling Nothing herKey]
                ]
                [(2, In)]
                [(2, Refused)]

    describe "FR-EYR-145 復旧" do
        let
            broken = recovering 1 0 (at Code) theirs [Revoke (at Laptop)]
        it "断られた復旧の後継は使えない。旧いコードは、採用された先端からなら使える" do
            judgingBut first' Map.empty required' [broken, recovering 2 1 (smuggled 0) laptop []]
                `shouldReturn` [(1, Refused), (2, Refused)]
            judgingBut
                first'
                Map.empty
                required'
                [broken, recovering 2 0 (at Code) (type' 21) [], entry 3 2 (Principal (sampleId 2) 1) (type' 21)]
                `shouldReturn` [(1, Refused), (2, In), (3, In)]
        it "断られた復旧の上に誰かが書き足していても、やり直しを選べば、旧いコードが使える" do
            let
                onward = [broken, entry 2 1 (at Phone) phone, recovering 3 2 (at Code) (type' 21) []]
            judgingBut first' Map.empty required' onward `shouldReturn` [(1, Refused), (2, In), (3, Refused)]
            judgingBut first' (Map.singleton (at Code) (sampleId 3)) required' onward
                `shouldReturn` [(1, Refused), (2, In), (3, In)]
