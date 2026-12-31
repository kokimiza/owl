-- | 届いた記録と、その本文が、書いた本人の名前になっているか（eyrie の設計書 8.11、AU6）。
module Domain.Book.Step.AttributionSpec (spec) where

import Data.Data (Data, Proxy (..), cast, gmapQ, gmapT, typeOf, typeRep)
import Data.Foldable (for_, toList)
import Data.List (sort)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Test.Hspec

import Data.Map.Strict qualified as Map

import Domain.Actor.Approval (ActorClaim (..))
import Domain.Actor.Registry (ActorError (..), PasskeyEvidence (..))
import Domain.Authority
import Domain.Authority.Carried
import Domain.Authority.Speaker
import Domain.Book
import Domain.Book.Step
import Domain.Event
import Domain.Membership (MemberRole (..))
import Domain.Shared.Actor (Actor (..), declaredUser)
import Support.Fixtures
import Support.History
import Support.Personnel hiding (put)
import Support.TypeWalk (Sample (..), fieldsLeadingTo)

import Domain.Actor.Registry qualified as Person


spec :: Spec
spec = describe "step for who wrote a record" do
    recorded <- runIO (historyTxs <$> richHistory)
    it "AU6 checks every constructor and field path to an actor, including nested containers" do
        (paths, missed) <-
            fieldsLeadingTo (typeRep (Proxy @Actor)) (Sample (ActorEvent (Person.ActorSignedOut (mkId 1))))
        missed `shouldBe` []
        sort paths
            `shouldBe` [ ("(:)", 1)
                       , ("(:)", 2)
                       , ("AccountingDecision", 2)
                       , ("Acquisition", 3)
                       , ("Assessment", 5)
                       , ("AssessmentEvent", 1)
                       , ("AssessmentProposed", 1)
                       , ("DecisionEvent", 1)
                       , ("DecisionInput", 9)
                       , ("DecisionProposed", 1)
                       , ("Evidence", 5)
                       , ("EvidenceAcquired", 1)
                       , ("EvidenceEvent", 1)
                       , ("EvidenceVerified", 1)
                       , ("Identified", 2)
                       , ("IngestionEvent", 1)
                       , ("Observation", 7)
                       , ("ObservationIdentified", 3)
                       , ("OriginalArtifact", 6)
                       , ("PreservationEvent", 1)
                       , ("PreservationRecord", 6)
                       , ("PreservationRecorded", 1)
                       , ("Reconciliation", 10)
                       , ("ReconciliationConfirmed", 2)
                       , ("ReconciliationConfirmedStatus", 1)
                       , ("ReconciliationEvent", 1)
                       , ("ReconciliationStarted", 1)
                       , ("ReconciliationSupersededStatus", 2)
                       , ("StatementImported", 2)
                       , ("StorageEvent", 1)
                       , ("Verification", 5)
                       ]
    it "AU6 preserves every actor in traversal order throughout the recorded history" do
        let
            reference :: Data a => a -> [Actor]
            reference x
                | Just actor <- cast x = [actor]
                | typeOf x == typeRep (Proxy @Text) = []
                | otherwise = concat (gmapQ reference x)
        for_ recorded \(_, events) -> for_ events \event ->
            actorsIn event `shouldBe` reference event
    let
        laptopToo = (Enrolled 0 0, Device laptop Bookkeeper)
        -- alice・bob は有効、carol は外した
        people =
            Map.fromList
                [ (Enrolled 0 n, permissionsOf s)
                | (n, s) <-
                    [ (0, Device laptop Bookkeeper)
                    , (1, Waiver)
                    , (2, Person alice Person.Owner)
                    , (3, Person bob Person.Member)
                    ]
                ]
        carol = mkId 13
        everyone = Map.insert (Enrolled 0 4) (permissionsOf (Person carol Person.Member)) people
        withBob = [(Enrolled 0 3, Person bob Person.Member), (Enrolled 0 5, Passkey bob bobKey)]
        withAlice = [(Enrolled 0 2, Person alice Person.Owner), (Enrolled 0 6, Passkey alice aliceKey)]
        tryAs who subjects events =
            ()
                <$ step
                    ( Standpoint
                        (1 :: Int)
                        (const True)
                        who
                        checkedNow
                        ( Backing
                            ( Basis
                                (Standing people everyone)
                                Map.empty
                                (using (laptopToo : subjects))
                                Nothing
                                Map.empty
                                Map.empty
                                Map.empty
                            )
                            []
                        )
                        (mkId 1)
                    )
                    events
                    nothingJudged
        nothing who subjects = tryAs who subjects []

    it "AU6 使った権限の持ち主と、違う名前では書けない" do
        nothing (RegisteredAs bob) [] `shouldBe` Right ()
        nothing (RegisteredAs bob) withBob `shouldBe` Right ()
        nothing (SaidToBe "bob") [] `shouldBe` Right ()
        nothing (RegisteredAs alice) withBob `shouldBe` Left (SpeaksForAnother bob)
        nothing (SaidToBe "bob") withBob `shouldBe` Left (SpeaksForAnother bob)

    it "二人の権限を使って、一人の名前だけを出す記録を断る" do
        nothing (RegisteredAs bob) (withBob <> withAlice) `shouldBe` Left (SpeaksForAnother alice)
        nothing (RegisteredAs alice) (withBob <> withAlice) `shouldBe` Left (SpeaksForAnother bob)

    it "登録のない利用者と、外した利用者の名前では書けない。空の名前でも書けない" do
        let
            refused = Left . NotAllowed . pure . BookActorError
        nothing (RegisteredAs carol) [] `shouldBe` refused (RetiredActor carol)
        nothing (RegisteredAs (mkId 14)) [] `shouldBe` refused (UnknownActor (mkId 14))
        nothing (SaidToBe " ") [] `shouldBe` refused EmptyActorName

    describe "本文の、判断した人・確かめた人" do
        let
            signed = [event | (_, events) <- recorded, event <- toList events, not (null (actorsIn event))]
            evidence = PasskeyEvidence bobKey "" "" ""
            session = (Enrolled 0 7, Session bob laptop (mkId 80))
            as actor = signing' actor
            cases =
                [ ("本人の名前", RegisteredAs bob, User (Registered bob), True)
                , ("ほかの利用者", RegisteredAs bob, User (Registered alice), False)
                , ("名乗りの記録に、登録した利用者", SaidToBe "bob", User (Registered bob), False)
                , ("名乗った名前", SaidToBe "bob", declaredUser "bob", True)
                , ("違う名乗り", SaidToBe "bob", declaredUser "alice", False)
                , ("使っていないサインイン", RegisteredAs bob, User (SignedIn bob (mkId 80)), False)
                , ("承認した、という記載", RegisteredAs bob, User (Approved bob evidence), False)
                ]
        it "主体のある記録が、七種類以上ある" $
            length (Map.fromList [(eventName event, ()) | event <- signed]) `shouldSatisfy` (>= 7)
        for_ cases \(what, who, actor, allowed) ->
            it ("AU6 " <> what <> (if allowed then "は書ける" else "は書けない")) $
                for_ signed \event ->
                    isSignedAsAnother (tryAs who [] [as actor event]) `shouldBe` not allowed
        it "AU6 承認した記録の本文にも、承認の段は書けない" $
            for_ signed \event ->
                isSignedAsAnother (tryAs (RegisteredAs bob) withBob [as (User (Approved bob evidence)) event])
                    `shouldBe` True
        it "サインインは、記録が使ったものだけを書ける" do
            let
                uses' = using [laptopToo, (Enrolled 0 3, Person bob Person.Member), session]
                may s = maySign uses' (RegisteredAs bob) (User (SignedIn bob (mkId s)))
            map may [80, 81] `shouldBe` [True, False]
            maySign uses' (RegisteredAs alice) (User (SignedIn bob (mkId 80))) `shouldBe` False


eventName :: DomainEvent -> String
eventName = unwords . take 2 . words . filter (/= '(') . show


isSignedAsAnother :: Either Refusal () -> Bool
isSignedAsAnother = \case
    Left (SignedAsAnother _) -> True
    _ -> False


-- | 本文の主体を、すべて置き換える。
signing' :: Actor -> DomainEvent -> DomainEvent
signing' actor = go
    where
        go :: Data a => a -> a
        go x
            | Just (_ :: Actor) <- cast x = fromMaybe x (cast actor)
            | otherwise = gmapT go x
