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
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Domain.Actor.Registry qualified as Person
import Domain.Authority qualified as Owl

import Ruling
import Threats


-- | そのコミットの後の様子を、規則に渡す形にしたもの。
basisIn :: Evaluated -> Int -> Basis Principal
basisIn e n = Basis (standingFrom id at') (lingeringPrincipals at') Map.empty Nothing Map.empty Map.empty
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
        it "許しに頼る端末の失効も断る。端末の失効そのものは効く" do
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
            standsIn e 2 (at Laptop) `shouldBe` (False, False)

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
