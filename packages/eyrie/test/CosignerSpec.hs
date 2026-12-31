-- | 連名の署名（FR-EYR-142）。ほかの主体の権限を使ったと書くだけでは、使ったことにならない。
module CosignerSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Cosigning
import Eyrie
import Eyrie.Application (Draft (..))
import Eyrie.Establish (createRecord)
import Eyrie.Format.Body
import Eyrie.Format.Commit
import Eyrie.Record (CommitRef (..), Done (..))
import Eyrie.Testing.Bank hiding (Close)
import Eyrie.Testing.Disk
import Eyrie.Testing.Passbook
import Eyrie.Testing.Scenario
import Passbooks
import Placing
import Support

import Eyrie.Definition qualified as Definition


spec :: Spec
spec = describe "FR-EYR-142 連名の署名" do
    describe "採否" judging
    describe "記録" recording


judging :: Spec
judging = do
    let
        newcomer = Enrol (Enrolment (Set.fromList [Write, Manage]) Nothing ItsSignature)
        verdict i (found, _) = Map.lookup (sampleId i) found
    it "署名のない主体の権限を使ったコミットを除外し、その登録は効かない" do
        e <- judged [using Set.empty [Approve] 1 origin [newcomer]]
        fmap (refusedFor [Unproven u]) (verdict 1 e) `shouldBe` Just True
        isActive (Principal (sampleId 1) 0) (snd e) `shouldBe` False

    it "署名していれば、採用し、登録も効く" do
        e <- judged [using (Set.singleton u) [Approve] 1 origin [newcomer]]
        verdict 1 e `shouldBe` Just Adopted
        isActive (Principal (sampleId 1) 0) (snd e) `shouldBe` True

    it "権限を使わずに頼るだけなら、署名は要らない" do
        e <- judged [using Set.empty [] 1 origin []]
        verdict 1 e `shouldBe` Just Adopted

    it "署名しても、失効した主体の権限は使えない" do
        e <- judged [control 1 origin a (Revoke u), using (Set.singleton u) [Approve] 2 (sampleId 1) []]
        fmap (refusedFor [NotActive u]) (verdict 2 e) `shouldBe` Just True

    it "鍵を持たないと登録した主体の権限は、署名なしで使える" do
        let
            waiver = Principal (sampleId 1) 0
            leaning =
                Recorded
                    ( Footprint
                        (sampleId 2)
                        ( Events
                            (sampleId 1)
                            (Signed a Set.empty (Map.fromList [(a, Set.singleton Write), (waiver, Set.singleton Approve)]))
                            Map.empty
                        )
                    )
                    []
        e <-
            judged [control 1 origin a (Enrol (Enrolment (Set.singleton Approve) Nothing NoProof)), leaning]
        verdict 2 e `shouldBe` Just Adopted

    it "引き継ぐ登録で、署名の要る主体を、要らない主体に変えられない" do
        let
            heir how = control 1 origin a (Enrol (Enrolment (Set.singleton Approve) (Just u) how))
        weakened <- judged [heir NoProof]
        fmap (refusedFor [ControlRefused 0]) (verdict 1 weakened) `shouldBe` Just True
        kept <- judged [heir ItsSignature]
        verdict 1 kept `shouldBe` Just Adopted

    it "登録が祖先にない主体の連名は、履歴に置けない" do
        progress <-
            receive [using (Set.singleton (Principal (sampleId 9) 0)) [] 1 origin []] (founding origin)
        refusedEntry progress `shouldBe` Map.singleton (sampleId 1) UnknownSigner


recording :: Spec
recording = do
    it "連名の署名があれば書け、写しなしでも写しからでも、同じ記録として開く" do
        (disk, _, seal) <- sealed
        (written, after') <- onDisk disk \store -> do
            now <- opening store
            h <- sole now
            approve now h seal (Map.singleton seal (signerFor "seal")) >>= outcome >>= pack >>= outcome
        (once, copied) <- onDisk after' opening
        -- 記録の鍵がなくても開けるのは、写しから読んだときだけである
        (again, _) <- onDisk copied \store -> openingWith custodian {findKey = const (pure (Right Nothing))} store >>= outcome
        answers once `shouldBe` answers written
        answers again `shouldBe` answers written
        [ b
          | c <- stored after'
          , EventsBody b _ _ _ _ <- [bodyContent (bodyOf c)]
          , Map.keys (jointly b) == [seal]
          ]
            `shouldSatisfy` ((== 1) . length)

    it "連名の署名なしに頼ったものと、違う鍵で署名したものは、書く前に断る" do
        (disk, _, seal) <- sealed
        ((), later) <- onDisk disk \store -> do
            r <- opening store
            h <- sole r
            approve r h seal Map.empty >>= shouldFailWith (NotAdopted (Unauthorised (Unproven seal :| [])))
            approve r h seal (Map.singleton seal (signerFor "founder"))
                >>= shouldFailWith (WrongSigner BadSignature)
        filesOf later `shouldBe` filesOf disk

    it "届いたものの連名の署名が偽りなら、知らない型でも、履歴に入れない" do
        (disk, r, seal) <- sealed
        h <- sole r
        let
            enrolling = (enrolledIn seal, nameFor disk (enrolledIn seal))
            together act = joined (following disk (rootOf r) h 0 act)
            joined body = case bodyContent body of
                EventsBody by new parent acts meta ->
                    body {
                        bodyContent = EventsBody by {jointly = Map.singleton seal (snd enrolling)} new parent acts meta
                        }
                _ -> body
        (forged, one) <-
            sealingWith "sample/1" ["founder", "founder"] (numbered 71 (together (approving seal)))
        (strange, two) <- sealingWith "sample/1" ["founder", "founder"] (numbered 72 (together unheard))
        (honest, three) <-
            sealingWith "sample/1" ["founder", "seal"] (numbered 73 (together (approving seal)))
        ((), _) <- onDisk disk \store -> do
            now <- opening store
            Done got _ <- importCommits now [one, two, three] >>= either (fail . show) pure
            turnedAway got `shouldMatchList` [Untrue forged BadSignature, Untrue strange BadSignature]
            added got `shouldBe` Set.singleton honest
        pure ()

    it "同じ登録に二人目の署名者を指定しても上書きしない" do
        let
            who = Enrolled (Principal (sampleId 1) 0)
        once <-
            either (fail . show) pure (Definition.cosign who (signerFor "founder") (foundingFor bookName))
        case Definition.cosign who (signerFor "seal") once of
            Left failure -> failure `shouldBe` Definition.DuplicateSigner who
            Right _ -> expectationFailure "二人目を受け付けた"

    it "根では、連名できない" do
        ((), disk) <- onDisk emptyDisk \store -> do
            let
                draft =
                    (foundingFor bookName) {
                        besides = Map.singleton (Enrolled (Principal (sampleId 1) 0)) (signerFor "founder")
                        }
            createRecord passbook custodian store bookName 0 (signerFor "founder") draft
                >>= shouldFailWith (Unplaced UnknownSigner)
        filesOf disk `shouldBe` Map.empty
    where
        approve r h seal others =
            append
                r
                (CommitRef h)
                (theFounder r)
                (signerFor "founder")
                (draftOf (approving seal :| [approving seal {enrolledAt = 1}])) {
                    besides = Map.mapKeys Enrolled others
                    }
        shouldFailWith reason = either (`shouldBe` reason) (const (expectationFailure "書けてしまった"))
