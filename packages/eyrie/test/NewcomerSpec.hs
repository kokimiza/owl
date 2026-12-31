-- | 登録される本人の署名（FR-EYR-143）。鍵を持つ本人の同意なしに登録できず、本人の署名は権限にならない。
module NewcomerSpec (spec) where

import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Cosigning
import Eyrie
import Eyrie.Application (Draft (..))
import Eyrie.Digest
import Eyrie.Establish (createRecord)
import Eyrie.Format.Body
import Eyrie.Format.Commit
import Eyrie.Open (openRecord)
import Eyrie.Record (CommitRef (..), Done (..))
import Eyrie.Testing.Bank hiding (Close)
import Eyrie.Testing.Disk
import Eyrie.Testing.Passbook
import Eyrie.Testing.Scenario
import FormatSamples (expected, nonceOf)
import Passbooks
import Placing
import Support


spec :: Spec
spec = describe "FR-EYR-143 登録される本人の署名" do
    describe "採否" introducing
    describe "記録" introduced


-- | 登録するコミットにも、本人の署名が要る鍵。
itsOwn :: Control Permission
itsOwn = Enrol (Enrolment (Set.singleton Approve) Nothing ItsSignatureThroughout)


-- | 番号 1 のコミットの、イベント @n@ が登録した主体。
mine :: Int -> Principal
mine = Principal (sampleId 1)


introducing :: Spec
introducing = do
    let
        verdict (found, _) = Map.lookup (sampleId 1) found
        adding with = using with [] 1 origin
    it "本人が連名していれば採用し、いなければ、だれが書いても除外する" do
        shown <- judged [adding (Set.singleton (mine 0)) [itsOwn]]
        verdict shown `shouldBe` Just Adopted
        isActive (mine 0) (snd shown) `shouldBe` True
        for_ [Set.empty, Set.singleton u] \with -> do
            missing <- judged [adding with [itsOwn]]
            fmap (refusedFor [Unshown 0]) (verdict missing) `shouldBe` Just True
            isActive (mine 0) (snd missing) `shouldBe` False

    it "二つ登録するなら、二つとも要る。一方の署名で、もう一方を代えられない" do
        one <- judged [adding (Set.singleton (mine 1)) [itsOwn, itsOwn]]
        fmap (refusedFor [Unshown 0]) (verdict one) `shouldBe` Just True
        both <- judged [adding (Set.fromList [mine 0, mine 1]) [itsOwn, itsOwn]]
        verdict both `shouldBe` Just Adopted

    it "登録していない番号を、連名に挙げられない" do
        for_ [Set.singleton (mine 1), Set.fromList [mine 0, mine 7]] \with -> do
            progress <- receive [adding with [itsOwn, Revoke u]] (founding origin)
            refusedEntry progress `shouldBe` Map.singleton (sampleId 1) UnknownSigner

    it "本人の署名は、権限に数えない。自分の登録を、自分の権限で許せない" do
        let
            itself =
                Recorded
                    ( Footprint
                        (sampleId 1)
                        ( Events
                            origin
                            ( Signed
                                a
                                (Set.singleton (mine 0))
                                (Map.fromList [(a, Set.fromList [Write, Manage]), (mine 0, Set.singleton Approve)])
                            )
                            (Map.singleton 0 itsOwn)
                        )
                    )
                    [Administer]
        e <- judged [itself]
        fmap (refusedFor [NotActive (mine 0)]) (verdict e) `shouldBe` Just True
        isActive (mine 0) (snd e) `shouldBe` False

    it "登録した後は、ほかの鍵と同じように、使うたびに署名が要る" do
        let
            later with =
                Recorded
                    ( Footprint
                        (sampleId 2)
                        ( Events
                            (sampleId 1)
                            (Signed a with (Map.fromList [(a, Set.singleton Write), (mine 0, Set.singleton Approve)]))
                            Map.empty
                        )
                    )
                    []
            after' with =
                Map.lookup (sampleId 2) . fst <$> judged [adding (Set.singleton (mine 0)) [itsOwn], later with]
        after' (Set.singleton (mine 0)) `shouldReturn` Just Adopted
        without <- after' Set.empty
        fmap (refusedFor [Unproven (mine 0)]) without `shouldBe` Just True

    it "引き継ぐ登録で、登録のときの署名を省けるように弱められない" do
        let
            heir how =
                Recorded
                    ( Footprint
                        (sampleId 2)
                        ( Events
                            (sampleId 1)
                            (Signed a Set.empty (Map.singleton a (Set.fromList [Write, Manage])))
                            (Map.singleton 0 (Enrol (Enrolment (Set.singleton Approve) (Just (mine 0)) how)))
                        )
                    )
                    [Administer]
        for_ [NoProof, ItsSignature] \how -> do
            (found, _) <- judged [adding (Set.singleton (mine 0)) [itsOwn], heir how]
            fmap (refusedFor [ControlRefused 0]) (Map.lookup (sampleId 2) found) `shouldBe` Just True


introduced :: Spec
introduced = do
    let
        welcome = governing itsOwn "seal"
        adding r h others =
            append
                r
                (CommitRef h)
                (theFounder r)
                (signerFor "founder")
                (draftOf (welcome :| [])) {besides = others}
        shouldFailWith reason = either (`shouldBe` reason) (const (expectationFailure "書けてしまった"))
    it "本人の署名があれば書け、写しなしでも写しからでも、同じ記録として開く" do
        (disk, _, _) <- sealed
        (written, after') <- onDisk disk \store -> do
            now <- opening store
            h <- sole now
            adding now h (Map.singleton (EnrolledHere 0) (signerFor "seal")) >>= outcome >>= pack >>= outcome
        (once, copied) <- onDisk after' opening
        (again, _) <- onDisk copied \store -> openingWith custodian {findKey = const (pure (Right Nothing))} store >>= outcome
        answers once `shouldBe` answers written
        answers again `shouldBe` answers written

    it "本人の署名がないものと、著者が代わりに署名したものは、書く前に断る" do
        (disk, _, _) <- sealed
        ((), later) <- onDisk disk \store -> do
            r <- opening store
            h <- sole r
            adding r h Map.empty >>= shouldFailWith (NotAdopted (Unauthorised (Unshown 0 :| [])))
            adding r h (Map.singleton (EnrolledHere 0) (signerFor "founder"))
                >>= shouldFailWith (WrongSigner BadSignature)
            adding r h (Map.singleton (EnrolledHere 1) (signerFor "seal"))
                >>= shouldFailWith (Unplaced UnknownSigner)
        filesOf later `shouldBe` filesOf disk

    it "届いたものの本人の署名が、違う鍵のものや、別のコミットから写したものなら、履歴に入れない" do
        (disk, r, _) <- sealed
        h <- sole r
        let
            joined body = case bodyContent body of
                EventsBody by _ parent acts meta -> body {bodyContent = EventsBody by (IntSet.singleton 0) parent acts meta}
                _ -> body
            body' n = numbered n (joined (following disk (rootOf r) h 0 welcome))
            signedBy' who i =
                sign (signerFor who) (messageOf "sample/1" i) >>= either (fail . show) (pure . Signature "sample/1")
        (forged, one) <- sealingWith "sample/1" ["founder", "founder"] (body' 81)
        (honest, two) <- sealingWith "sample/1" ["founder", "seal"] (body' 82)
        prepared <- either (fail . show) pure (prepare standardMethods (body' 83))
        three <- do
            signatures <- sequenceA [signedBy' "founder" (preparedIdentity prepared), signedBy' "seal" honest]
            closed <- maybe (fail "封をできない") pure (close signatures prepared)
            either (fail . show) pure (sealCommit (expected "鍵" (sampleRecordKey 1)) (nonceOf 83) closed)
        ((), _) <- onDisk disk \store -> do
            now <- opening store
            Done got _ <- importCommits now [one, two, three] >>= either (fail . show) pure
            turnedAway got
                `shouldMatchList` [Untrue forged BadSignature, Untrue (preparedIdentity prepared) BadSignature]
            added got `shouldBe` Set.singleton honest
        pure ()

    it "FR-EYR-020 知らない型の中の登録なら、偽りとは言わずに待ち、読めるようになってから確かめる" do
        (disk, r, _) <- sealed
        h <- sole r
        let
            unknown' = (governing itsOwn "seal") {typeName = "tomorrow"}
            joined body = case bodyContent body of
                EventsBody by _ parent acts meta -> body {bodyContent = EventsBody by (IntSet.singleton 0) parent acts meta}
                _ -> body
            body' = numbered 84 (joined (following disk (rootOf r) h 0 unknown'))
            -- 新しい版の利用側。知らなかった型を、登録として読む
            understanding =
                passbook {
                    decodeEvent = \e ->
                        decodeEvent passbook (if typeName e == "tomorrow" then e {typeName = "govern"} else e)
                    }
        for_ [("seal", 0), ("founder", 1)] \(who, refused') -> do
            (_, bytes) <- sealingWith "sample/1" ["founder", who] body'
            ((), held) <- onDisk disk \store -> do
                now <- opening store
                Done got _ <- importCommits now [bytes] >>= either (fail . show) pure
                [() | NotUnderstood _ _ <- troubles (recordNow got)] `shouldBe` [()]
                length (troubles (recordNow got)) `shouldBe` 1
            -- 写しを作らせてから、同じ版の写しのまま、読める利用側で開く。確かめていない署名を、写しから信じない
            (_, copied) <- onDisk held opening
            (Done able _, _) <- onDisk copied \store -> openRecord understanding custodian store >>= either (fail . show) pure
            [reason | Rejected _ reason <- troubles able] `shouldBe` replicate refused' BadSignature
            length (troubles able) `shouldBe` refused'

    it "根は、著者のほかに本人の署名が要る主体を登録できない" do
        ((), disk) <- onDisk emptyDisk \store -> do
            let
                draft = foundingFor bookName
            createRecord
                passbook
                custodian
                store
                bookName
                0
                (signerFor "founder")
                draft {said = said draft <> (welcome :| [])}
                >>= \case
                    Left (Unplaced (UnshownInRoot _)) -> pure ()
                    Left other -> expectationFailure (show other)
                    Right _ -> expectationFailure "書けてしまった"
        filesOf disk `shouldBe` Map.empty
