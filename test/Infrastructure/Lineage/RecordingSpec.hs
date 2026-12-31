{- | 帳簿を作り、書き、開き直す（packages/eyrie/docs/design/08-owl.md 8.11、11-owl-interplay.md 11.1）。

鍵も暗号も保存先も、実物を使う。
-}
module Infrastructure.Lineage.RecordingSpec (spec) where

import Control.Monad (foldM, when)
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.Foldable (for_, toList, traverse_)
import Data.List (isInfixOf)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Maybe (isNothing, mapMaybe)
import Data.Text.Encoding (decodeUtf8)
import Eyrie hiding (Judged, Refusal, Standpoint (..), Trouble)
import System.Directory (listDirectory, removeFile)
import System.FilePath ((</>))
import System.Mem (performMajorGC)
import System.Mem.Weak (deRefWeak, mkWeakPtr)
import Test.Hspec

import Control.Exception qualified as Strictly
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Application.Command.Env (CommandEnv (..), committedEvents, committedState)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Domain.Actor.Approval (ActorClaim (..))
import Domain.Actor.Registry (ActorEvent (..), NewCredential (..))
import Domain.Authority.Key (VerifyingKey (..))
import Domain.Authority.Speaker (Speaker (..))
import Domain.Book (BookCommand (..), bookIdentity)
import Domain.Book.Settings (bookId)
import Domain.Book.Step (Judged (..))
import Domain.Event (DomainEvent (..))
import Domain.Membership
import Domain.Shared.Actor (Actor (User), declaredUser)
import Domain.Shared.Change (ChangeCategory (ErrorCorrection))
import Domain.Shared.Id (Id (..))
import Domain.Shared.Ref (EntityRef (RefFact))
import Infrastructure.Crypto.KeyStore
import Infrastructure.Crypto.Recovery (newRecoveryCode)
import Infrastructure.Lineage.Application (bookApplication)
import Infrastructure.Lineage.Envelope
import Infrastructure.Lineage.KeyRing
import Infrastructure.Lineage.Recording
import Infrastructure.Lineage.RecoveryKey
import Infrastructure.Lineage.Signing (passkeySigner)
import Infrastructure.Membership (ensurePeerKeys)
import Infrastructure.OpenBook.Session.Lineage (storeErrorOf)
import Infrastructure.Store.Layout.Failure (StoreError (RecordKeysAbsent))
import Support.AppFixtures (envOn, expectCommitted, purchase)
import Support.Fixtures
import Support.Lineage
import Support.PasskeyFixture
import Support.Personnel (alice, bob)
import Support.Stepping (decided, decisionInput, recordFact)
import Support.Store (memoryKeyStore)
import Support.TempDir (withTempDir)

import Domain.Actor.Registry qualified as Person
import Domain.Assessment qualified as Assessment
import Domain.Decision qualified as Decision
import Domain.Fact qualified as Fact
import Domain.Policy qualified as Policy


attachments :: Made -> IO [Attachment]
attachments made = toList . attachedOnes <$> (attachedTo (localStore (folder made)) >>= expectRight "付帯物")


-- | 鍵ごとの、封筒の数。
envelopeCounts :: Made -> IO [Int]
envelopeCounts made = do
    there <- attachments made
    pure (Map.elems (Map.fromListWith (+) [(keyInside to, 1) | Just to <- map addressed there]))


spec :: Spec
spec = describe "Infrastructure.Lineage.Recording" do
    it "C3 refuses a stale correction after its error assessment is replaced and the record reopened" $ making \made -> do
        let
            store = localStore (folder made)
            statement book commands = do
                state <- expectJust "agreed" (agreedOn book)
                events <- expectJust "events" (nonEmpty (decided state commands))
                pure (saying events)
            write book commands = do
                next <- statement book commands
                recordIn (desk made) store book next >>= expectRight "record"
            assessment =
                Assessment.AssessmentInput
                    ( Assessment.ErrorInput
                        (RefFact (mkId 50) :| [])
                        (Fact.KnowledgeInput (day 2027 3 1) Nothing)
                        (Assessment.Yes why)
                        (Assessment.Yes why)
                        (Assessment.Undetermined why)
                        Assessment.CurrentPeriodError
                    )
                    why
                    []
                    (declaredUser "owner")
                    (day 2027 3 1)
            correction =
                (decisionInput (Decision.NoPosting (Just "軽微"))) {
                    Decision.inputKind = Decision.NonRecognition
                    , Decision.inputTreatment = Policy.NoEntry
                    , Decision.inputChange = Just (ErrorCorrection (mkId 40 :| []))
                    }
        base <- write (held made) [recordFact 50]
        assessed <-
            write
                base
                [ WriteAssessment (Assessment.ProposeAssessment (mkId 40) assessment)
                , WriteAssessment (Assessment.ConfirmAssessment (mkId 40))
                ]
        proposed <- write assessed [WriteDecision (Decision.ProposeDecision (mkId 60) correction)]
        stale <- statement proposed [WriteDecision (Decision.ConfirmDecision (mkId 60) Nothing)]
        replaced <-
            write proposed [WriteAssessment (Assessment.SupersedeAssessment (mkId 40) (mkId 41) assessment why)]
        let
            reopen = openLineage (organization made) (desk made) store >>= expectRight "reopen"
        again <- reopen
        rejected <- recordIn (desk made) store again stale
        either show (const "accepted") rejected `shouldSatisfy` ("ErrorAssessmentUnavailable" `isInfixOf`)
        expected <- stateIn replaced
        (reopen >>= stateIn) `shouldReturn` expected

    it "UC-001 INV-016 作った帳簿は、開き直しても同じ状態になる" $ making \made -> do
        first' <- stateIn (held made)
        again <- openLineage (organization made) (desk made) (localStore (folder made)) >>= expectRight "開く"
        stateIn again `shouldReturn` first'
        fmap bookId (bookIdentity first') `shouldBe` Just (deskBook (desk made))

    it "NFR-EYR-006 replays small purchases across batches exactly as one record at a time" $ making \made -> do
        let
            here = desk made
            store' = localStore (folder made)
            app = bookApplication (deskBook here) (organization made) Map.empty
            ordinary = rule (ruling app)
            serial = app {ruling = (ruling app) {rule = Rule (start ordinary) (step ordinary)}}
            addOne (book, opened) seed = do
                saved <- expectCommitted (recordTransaction (envOn seed) book purchase)
                newer <- recordIn here store' opened (saying (committedEvents saved)) >>= expectRight "record"
                pure (committedState saved, newer)
            inspect depth application' = do
                seen <- withRecord depth application' (custodyOf here) store' \done -> do
                    let
                        evaluated = completed done \_ record -> calculated record
                    pure (judgements evaluated, adoptedHeads evaluated, reading evaluated)
                expectRight "open" seen
        _ <- foldM addOne (created made, held made) [2 .. 42]
        expected <- inspect Whole serial
        inspect Whole app `shouldReturn` expected
        inspect Compared app `shouldReturn` expected
        inspect Compared app `shouldReturn` expected

    it "INV-016 ほかの帳簿の作成を、この帳簿の最初の記録にはできない" $ making \made -> withTempDir \elsewhere -> do
        let
            other = (desk made) {deskBook = mkId 77}
            Id bookRaw = deskBook other
            Id peerRaw = deskPeer other
        _ <- ensurePeerKeys (deskStore other) bookRaw peerRaw >>= expectRight "端末の鍵"
        refused <-
            foundLineage
                (organization made)
                other
                (localStore elsewhere)
                ( Founding
                    (SaidToBe "owner")
                    (envRecordedAt (envOn 1))
                    (createdEvents made)
                    (code made)
                    (recovery made)
                )
        either show (const "作れた") refused `shouldSatisfy` ("FromElsewhere" `isInfixOf`)

    it "FR-MEM-005 記録の鍵の封筒を、端末と復旧の鍵の二つに作る。開き直しても増えない" $ making \made -> do
        before' <- attachments made
        length [() | Just _ <- map addressed before'] `shouldBe` 2
        _ <- openLineage (organization made) (desk made) (localStore (folder made)) >>= expectRight "開く"
        later <- attachments made
        Set.fromList (map payload later) `shouldBe` Set.fromList (map payload before')

    it "鍵の置き場から記録の鍵が消えても、端末の封筒から取り込んで開く" $ making \made -> do
        let
            Id book = deskBook (desk made)
            Id peer = deskPeer (desk made)
        emptied <- memoryKeyStore
        for_ [SigningKey, ExchangeKey] \slot -> do
            key <- readKey (deskStore (desk made)) book peer slot >>= expectRight "鍵" >>= expectJust "鍵"
            writeKey emptied book peer slot key >>= (`shouldBe` Right ())
        again <-
            openLineage (organization made) (desk made) {deskStore = emptied} (localStore (folder made))
                >>= expectRight "開く"
        (==) <$> stateIn again <*> stateIn (held made) `shouldReturn` True

    it "FR-MEM-005 鍵も封筒もなくて開けなければ、壊れたと言わず、足りない鍵の名前を示す" $ making \made -> do
        emptied <- memoryKeyStore
        listDirectory (folder made </> "attached")
            >>= traverse_ (removeFile . ((folder made </> "attached") </>))
        refused <-
            openLineage (organization made) (desk made) {deskStore = emptied} (localStore (folder made))
        let
            using = case held made of
                OpenLineage r _ ->
                    foldMap
                        (Map.keysSet . keyHolders)
                        (mapMaybe (authorityOf (calculated r)) (toList (adoptedHeads (calculated r))))
        Set.size using `shouldBe` 1
        either lackedToOpen (const Set.empty) refused `shouldBe` using
        let
            expected = RecordKeysAbsent (map (decodeUtf8 . convertToBase Base16 . keyNameBytes) (Set.toAscList using))
        either (Just . storeErrorOf (folder made)) (const Nothing) refused `shouldBe` Just expected
        storeErrorOf (folder made) (IncompleteRecord using) `shouldBe` expected

    it "復旧の鍵を復旧コードで開け、封筒から記録の鍵を取り戻せる" $ making \made -> do
        there <- attachments made
        record <- expectJust "記録の名前" (deskRecord (desk made))
        [key] <- pure (openedRecovery record (code made) there)
        length [() | Just _ <- map (unwrapped record (recoveryExchange key)) there] `shouldBe` 1

    it "FR-MEM-001 続けて書いた記録を、開き直して読める" $ making \made -> do
        rotated <-
            recordIn
                (desk made)
                (localStore (folder made))
                (held made)
                (saying (MembershipEvent (DataKeyRotated 2) :| []))
                >>= expectRight "鍵の更新"
        envelopeCounts made `shouldReturn` [2, 2]
        again <- openLineage (organization made) (desk made) (localStore (folder made)) >>= expectRight "開く"
        (==) <$> stateIn again <*> stateIn rotated `shouldReturn` True

    it "書いた後に止まって封筒ができていなくても、次に開いたときに作る" $ making \made -> do
        there <- listDirectory (folder made </> "attached")
        for_ there \name -> do
            bytes' <- BS.readFile (folder made </> "attached" </> name)
            when ("owl/record-key" `BS.isInfixOf` bytes') (removeFile (folder made </> "attached" </> name))
        envelopeCounts made `shouldReturn` []
        _ <- openLineage (organization made) (desk made) (localStore (folder made)) >>= expectRight "開く"
        envelopeCounts made `shouldReturn` [2]

    it "FR-MEM-005 使った復旧の鍵は終わる。新しいコードで開く鍵だけが、過去の記録も読める" $ making \made -> do
        nextCode <- newRecoveryCode
        nextKey <- newRecoveryKey
        let
            rotating = saying (MembershipEvent (DataKeyRotated 2) :| [])
            byCode key = rotating {through = Recovering key nextCode nextKey}
        later <-
            recordIn (desk made) (localStore (folder made)) (held made) (byCode (recovery made))
                >>= expectRight "更新"
        again <- recordIn (desk made) (localStore (folder made)) later (byCode (recovery made))
        either show (const "書けた") again `shouldBe` "RecoverySpent"
        there <- attachments made
        record <- expectJust "記録の名前" (deskRecord (desk made))
        [key] <- pure (openedRecovery record nextCode there)
        Set.size (Set.fromList [n | Just (n, _) <- map (unwrapped record (recoveryExchange key)) there])
            `shouldBe` 2

    it "FR-EYR-129 記録が増えると、書いた後に一つのファイルへまとめる。まとめても同じ状態で開く" $ making \made -> do
        (_, written) <- purchasing made 260
        loose <- listDirectory (folder made </> "commits")
        length loose `shouldSatisfy` (< 20)
        again <- openLineage (organization made) (desk made) (localStore (folder made)) >>= expectRight "開く"
        (==) <$> stateIn again <*> stateIn written `shouldReturn` True

    it "NFR-EYR-001 書き続けても、書く前の帳簿をメモリに残さない" $ making \made -> do
        (_, OpenLineage early _) <- purchasing made 3
        watched <- Strictly.evaluate early >>= \r -> mkWeakPtr r Nothing
        let
            renewing book version =
                recordIn
                    (desk made)
                    (localStore (folder made))
                    book
                    (saying (MembershipEvent (DataKeyRotated version) :| []))
                    >>= expectRight "鍵の更新"
        later <- foldM renewing (OpenLineage early []) [2, 3]
        _ <- stateIn later
        performMajorGC
        isNothing <$> deRefWeak watched `shouldReturn` True
        -- 後の帳簿は、まだ使える
        fmap bookId . bookIdentity <$> stateIn later `shouldReturn` Just (deskBook (desk made))

    it "FR-ACT-004 FR-EYR-143 パスキーを足す記録は、そのパスキー自身の署名がなければ書けない" $ making \made -> do
        let
            enrolling =
                ActorEvent (ActorRegistered alice "山田" Person.Owner)
                    :| [ActorEvent (CredentialAdded alice (NewCredential testCredentialId testPublicKey "鍵"))]
            writing signers = do
                nextCode <- newRecoveryCode
                nextKey <- newRecoveryKey
                recordIn
                    (desk made)
                    (localStore (folder made))
                    (held made)
                    (saying enrolling) {
                        signerFor = signers
                        , through = Recovering (recovery made) nextCode nextKey
                        }
            with scalar = \case
                PasskeyVerifier _ -> Just (passkeySigner (fmap Right . answerTo (organization made) scalar))
                _ -> Nothing
        unsigned <- writing (const Nothing) >>= either pure (const (fail "署名がないのに書けた"))
        show unsigned `shouldContain` "SignerMissing"
        forged <- writing (with otherScalar) >>= either pure (const (fail "別の鍵で書けた"))
        show forged `shouldContain` "WrongSigner"
        added <- writing (with testScalar) >>= expectRight "登録"
        -- 登録した本人として、承認を付けて書く
        evidence <- answerTo (organization made) testScalar "下書き"
        approvedOnce <-
            recordIn
                (desk made)
                (localStore (folder made))
                added
                (saying (ActorEvent (ActorRegistered bob "佐藤" Person.Member) :| [])) {
                    actingAs = User (Approved alice evidence)
                    , signerFor = with testScalar
                    }
                >>= expectRight "承認"
        again <- openLineage (organization made) (desk made) (localStore (folder made)) >>= expectRight "開く"
        (==) <$> stateIn again <*> stateIn approvedOnce `shouldReturn` True
        fmap judgedDirectory (agreedOn again) `shouldBe` fmap judgedDirectory (agreedOn approvedOnce)
