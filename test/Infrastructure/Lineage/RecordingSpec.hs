{- | 帳簿を作り、書き、開き直す（packages/eyrie/docs/design/08-owl.md 8.11、11-owl-interplay.md 11.1）。

鍵も暗号も保存先も、実物を使う。
-}
module Infrastructure.Lineage.RecordingSpec (spec) where

import Control.Monad (when)
import Data.Foldable (for_, toList)
import Data.List.NonEmpty (NonEmpty (..))
import Eyrie hiding (Judged, Refusal, Standpoint (..), Trouble)
import System.Directory (createDirectory, listDirectory, removeFile)
import System.FilePath ((</>))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Application.Command.Book.CreateBook (createBook)
import Application.Command.Env
import Domain.Actor.Approval (ActorClaim (..))
import Domain.Actor.Registry (ActorEvent (..), NewCredential (..))
import Domain.Authority.Key (VerifyingKey (..))
import Domain.Authority.Speaker (Speaker (..))
import Domain.Book (BookId, BookState, bookIdentity, bookMembership, emptyBookState)
import Domain.Book.Settings (bookId)
import Domain.Book.Step (Judged (..))
import Domain.Event (DomainEvent (..))
import Domain.Membership
import Domain.Shared.Actor (Actor (User), declaredUser)
import Domain.Shared.Id (Id (..))
import Infrastructure.Crypto.KeyStore
import Infrastructure.Crypto.Recovery (newRecoveryCode)
import Infrastructure.Crypto.Recovery.Code (RecoveryCode)
import Infrastructure.Lineage.Envelope
import Infrastructure.Lineage.KeyRing
import Infrastructure.Lineage.Recording
import Infrastructure.Lineage.RecoveryKey
import Infrastructure.Lineage.Signing (passkeySigner)
import Infrastructure.Membership (ensurePeerKeys)
import Support.AppFixtures
import Support.Fixtures
import Support.PasskeyFixture
import Support.Personnel (alice, bob)
import Support.Store (memoryKeyStore)
import Support.TempDir (withTempDir)

import Domain.Actor.Registry qualified as Person


-- | 作り終えた帳簿と、その置き場と、復旧に要るもの。
data Made = Made {
    folder :: FilePath
    , desk :: Desk
    , organization :: OrganizationId
    , code :: RecoveryCode
    , recovery :: RecoveryKey
    , held :: OpenLineage
    }


-- | 実際の画面と同じように、端末の鍵を作り、ユースケースの答えを記録する。
making :: (Made -> IO a) -> IO a
making act = withTempDir \parent -> do
    let
        place = parent </> "record"
        env = envOn 1
    createDirectory place
    keys <- memoryKeyStore
    firstKey <- newRecoveryKey
    recovering <- newRecoveryCode
    let
        book = freshId 1 env :: BookId
        Id bookRaw = book
        Id peerRaw = dummyPeer
    (signing, exchange) <- ensurePeerKeys keys bookRaw peerRaw >>= expectRight "端末の鍵"
    verifier <- expectJust "復旧の公開鍵" (recoveryVerifier firstKey)
    created <-
        expectCommitted
            ( createBook
                env {envFounder = Just (OrganizationFounder dummyPeer verifier signing exchange)}
                emptyBookState
                createRequest
            )
    let
        here = Desk book dummyPeer keys
    fmap bookId (bookIdentity (committedState created)) `shouldBe` Just book
    org <- expectJust "組織" (membershipOrganization (bookMembership (committedState created)))
    founded <-
        foundLineage
            org
            here
            (localStore place)
            (Founding (SaidToBe "owner") (envRecordedAt env) (committedEvents created) recovering firstKey)
            >>= expectRight "作成"
    act (Made place here org recovering firstKey founded)


stateIn :: OpenLineage -> IO BookState
stateIn = fmap judgedBook . expectJust "合わせた状態" . agreedOn


attachments :: Made -> IO [Attachment]
attachments made = toList . attachedOnes <$> (attachedTo (localStore (folder made)) >>= expectRight "付帯物")


-- | 鍵ごとの、封筒の数。
envelopesIn :: Made -> IO [Int]
envelopesIn made = do
    there <- attachments made
    pure (Map.elems (Map.fromListWith (+) [(keyInside to, 1) | Just to <- map addressed there]))


spec :: Spec
spec = describe "Infrastructure.Lineage.Recording" do
    it "UC-001 INV-016 作った帳簿は、開き直しても同じ状態になる" $ making \made -> do
        first' <- stateIn (held made)
        again <- openLineage (organization made) (desk made) (localStore (folder made)) >>= expectRight "開く"
        stateIn again `shouldReturn` first'
        fmap bookId (bookIdentity first') `shouldBe` Just (deskBook (desk made))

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
        envelopesIn made `shouldReturn` [2, 2]
        again <- openLineage (organization made) (desk made) (localStore (folder made)) >>= expectRight "開く"
        (==) <$> stateIn again <*> stateIn rotated `shouldReturn` True

    it "書いた後に止まって封筒ができていなくても、次に開いたときに作る" $ making \made -> do
        there <- listDirectory (folder made </> "attached")
        for_ there \name -> do
            bytes' <- BS.readFile (folder made </> "attached" </> name)
            when ("owl/record-key" `BS.isInfixOf` bytes') (removeFile (folder made </> "attached" </> name))
        envelopesIn made `shouldReturn` []
        _ <- openLineage (organization made) (desk made) (localStore (folder made)) >>= expectRight "開く"
        envelopesIn made `shouldReturn` [2]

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
    where
        saying events =
            Statement {
                through = ThisDevice
                , actingAs = declaredUser "owner"
                , begunWith = Nothing
                , statedAt = envRecordedAt (envOn 2)
                , stating = events
                , erasingValues = []
                , signerFor = const Nothing
                }
