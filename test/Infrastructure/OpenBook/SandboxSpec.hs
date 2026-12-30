-- | 仮想帳簿の保存・切り替えと、正本との分離（設計書 6.24.8・9.1、MG16・MG17、FR-MGT-008）。
module Infrastructure.OpenBook.SandboxSpec (spec) where

import Control.Monad (filterM)
import Data.ByteString (ByteString)
import Data.Foldable (for_)
import Data.List (sort)
import Data.Map.Strict (Map)
import Data.Maybe (isJust)
import System.Directory
    ( copyFile
    , createDirectoryIfMissing
    , doesDirectoryExist
    , doesFileExist
    , listDirectory
    , removeFile
    )
import System.FilePath (takeFileName, (</>))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.UUID.Types qualified as UUID

import Application.Command.Actor.Manage (changeApprovalPolicy)
import Application.Command.Policy.AdoptPolicyVersion (adoptPolicyVersion)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Policy.AdoptPolicyVersion
import Domain.Actor (ActorClaim (..), credentialId, credentialKey, maxSessionLength)
import Domain.Book (bookLedger, bookPolicies)
import Domain.Book.Account (AccountId)
import Domain.Ledger.JournalEntry (deriveNetByAccount)
import Domain.Management.Tags (SandboxId)
import Domain.Sandbox
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Id (Id (..))
import Domain.Shared.Money (RoundingMethod (HalfUp))
import Infrastructure.OpenBook hiding (ApprovalRequired)
import Infrastructure.Passkey (verifyEvidenceAssertion)
import Query.SandboxView (SandboxView (..), isStale)
import Support.AppFixtures (purchase)
import Support.ApprovalBook
import Support.Fixtures (expectJust, lastOf)
import Support.PasskeyFixture (makeEvidence)
import Support.Store (testPeer)

import Domain.Actor qualified as Actor


-- | 仮想帳簿の置き場を除く、帳簿のフォルダの中身。
canonicalFiles :: FilePath -> IO (Map FilePath ByteString)
canonicalFiles root = Map.fromList <$> (traverse contents =<< under root)
    where
        contents file = (file,) <$> BS.readFile file
        under dir
            | dir == sandboxes root = pure []
            | otherwise = do
                paths <- map (dir </>) <$> listDirectory dir
                files <- filterM doesFileExist paths
                folders <- filterM doesDirectoryExist paths
                (files <>) . concat <$> traverse under folders


sandboxes :: FilePath -> FilePath
sandboxes root = root </> ".owl" </> "sandbox"


folder :: FilePath -> SandboxId -> FilePath
folder root (Id i) = sandboxes root </> UUID.toString i


-- | 仮想帳簿の記録のコミットファイル。
commitFiles :: FilePath -> SandboxId -> IO [FilePath]
commitFiles root i = do
    let
        commits = folder root i </> "record" </> "commits"
    names <- listDirectory commits
    pure [commits </> name | name <- names]


-- | 今の末端から仮想帳簿を作り、切り替える。
simulated :: ApprovalBook -> IO (SandboxId, OpenBook)
simulated given = do
    base <- lastOf "the tips" (openedTips (approvalBook given))
    sandbox <- createSandboxBook (approvalBook given) "試算" base >>= accepted
    opened <- selectSandbox (approvalBook given) (sandboxId sandbox) >>= accepted
    pure (sandboxId sandbox, opened)


record :: OpenBook -> IO OpenBook
record book = fst <$> (runUseCase book (\env st -> recordTransaction env st purchase) >>= accepted)


reopened :: ApprovalBook -> IO (Either StoreError OpenBook)
reopened given =
    openWorkingBook
        (approvalKeys given)
        testPeer
        (openedActor (approvalBook given))
        (approvalRoot given)


balances :: OpenBook -> Map AccountId Integer
balances book = deriveNetByAccount (bookLedger (openedState book))


-- | 会計方針の採用（承認を必須にした組織では、本人の承認が要る）。
policyChange :: AdoptPolicyVersionRequest
policyChange = AdoptPolicyVersionRequest Prospective (read "2027-07-01") (Just HalfUp) Nothing "端数処理を四捨五入に変更"


spec :: Spec
spec = describe "仮想帳簿（6.24.8）" do
    it "MG16 作成・切り替え・記録・差分・破棄のどれも、正本のファイルを一つも変えない" $
        withApprovalBook \given -> do
            original <- canonicalFiles (approvalRoot given)
            Map.size original `shouldSatisfy` (> 0)
            (i, opened) <- simulated given
            once <- record opened
            twice <- record once
            balances twice `shouldNotBe` balances (approvalBook given)
            viewRecorded <$> openedSandboxView twice `shouldBe` Just 2
            canonicalFiles (approvalRoot given) `shouldReturn` original
            discardSandboxBook (approvalBook given) i >>= accepted
            canonicalFiles (approvalRoot given) `shouldReturn` original
            canonical <- openWith (approvalKeys given) (approvalRoot given)
            openedTips canonical `shouldBe` openedTips (approvalBook given)
    it "FR-MGT-008 開き直しても、選んだ仮想帳簿の続きから記録できる" $
        withApprovalBook \given -> do
            (_, opened) <- simulated given
            once <- record opened
            again <- reopened given >>= accepted
            openedSource again `shouldBe` openedSource once
            openedState again `shouldBe` openedState once
            twice <- record again
            viewRecorded <$> openedSandboxView twice `shouldBe` Just 2
    it "MG17 正本が進むと古くなったと示し、起点と仮想帳簿の内容は変えない" $
        withApprovalBook \given -> do
            (_, opened) <- simulated given
            fmap isStale (openedSandboxView opened) `shouldBe` Just False
            _ <- record (approvalBook given)
            again <- reopened given >>= accepted
            view <- expectJust "the sandbox view" (openedSandboxView again)
            isStale view `shouldBe` True
            viewBase view `shouldBe` viewBase (maybe view id (openedSandboxView opened))
            openedState again `shouldBe` openedState opened
    it "MG16 正本に書く手続きに仮想帳簿を渡しても、正本に書かない" $
        withApprovalBook \given -> do
            (_, opened) <- simulated given
            original <- canonicalFiles (approvalRoot given)
            prepared <-
                prepareUseCase (approvalBook given) (\env st -> recordTransaction env st purchase) >>= accepted
            (() <$) <$> saveCommitted opened prepared
                >>= (`shouldBe` Left (SandboxRefused SandboxCanonicalOnly))
            canonicalFiles (approvalRoot given) `shouldReturn` original
    it "MG17 正本でだけ記録するもの（承認の方針）は、仮想帳簿ではスマートフォンを求めずに断り、何も残さない" $
        withApprovalBook \given -> do
            (i, opened) <- simulated given
            let
                asked = Presence (Just (approvalOwner given)) True (\_ -> fail "asked for the phone")
            held <- listDirectory (folder (approvalRoot given) i)
            (() <$)
                <$> runUseCase
                    opened {openedPresence = Just asked}
                    (\env st -> changeApprovalPolicy env st Actor.ApprovalOptional)
                >>= (`shouldBe` Left (SandboxRefused SandboxCanonicalOnly))
            listDirectory (folder (approvalRoot given) i) `shouldReturn` held
    it "MG16 本人の承認が要る方針の変更も、スマートフォンを求めずに試算し、正本の方針は変えない" $
        withApprovalBook \given -> do
            (_, opened) <- simulated given
            let
                asked = Presence (Just (approvalOwner given)) True (\_ -> fail "asked for the phone")
            (changed, _) <-
                runUseCase opened {openedPresence = Just asked} (\env st -> adoptPolicyVersion env st policyChange)
                    >>= accepted
            bookPolicies (openedState changed) `shouldNotBe` bookPolicies (openedState opened)
            again <- reopened given >>= accepted
            openedState again `shouldBe` openedState changed
            canonical <- openWith (approvalKeys given) (approvalRoot given)
            bookPolicies (openedState canonical) `shouldBe` bookPolicies (openedState (approvalBook given))
    it "FR-ACT-010 仮想帳簿を使っている間のサインインは正本に記録し、仮想帳簿に戻る" $
        withApprovalBook \given -> do
            (_, opened) <- simulated given
            (signedIn, local) <-
                beginSession phoneCeremony maxSessionLength opened (approvalOwner given) >>= accepted
            openedActor signedIn `shouldBe` User (SignedIn (approvalOwner given) (localSessionId local))
            openedSource signedIn `shouldBe` openedSource opened
            canonical <- openWith (approvalKeys given) (approvalRoot given)
            openedTips canonical `shouldNotBe` openedTips (approvalBook given)
            again <- reopened given >>= accepted
            fst <$> currentClaim again Nothing Nothing `shouldReturn` openedActor signedIn
            ended <- endSession signedIn >>= accepted
            fmap openedSource ended `shouldBe` Just (openedSource opened)
    it "9.1 仮想帳簿の記録を正本の記録に写しても、正本の Tx として読まない" $
        withApprovalBook \given -> do
            (i, opened) <- simulated given
            _ <- record opened
            files <- commitFiles (approvalRoot given) i
            length files `shouldSatisfy` (> 0)
            let
                target = approvalRoot given </> "record" </> "commits"
            createDirectoryIfMissing True target
            for_ files \file ->
                copyFile file (target </> takeFileName file)
            canonical <-
                openBook (approvalKeys given) testPeer (openedActor (approvalBook given)) (approvalRoot given)
            either (const (openedTips (approvalBook given))) openedTips canonical
                `shouldBe` openedTips (approvalBook given)
    for_
        [
            ( "途中の Tx が欠けた"
            , \_ _ middle -> removeFile middle
            )
        ,
            ( "Tx が書き換わった"
            , \_ _ middle -> do
                bytes <- BS.readFile middle
                BS.writeFile middle (BS.drop 1 bytes)
            )
        ,
            ( "起点の記録がない"
            , \root i _ -> commitFiles root i >>= \files -> for_ files removeFile
            )
        ,
            ( "切り替えの記録が壊れた"
            , \root _ _ -> BS.writeFile (sandboxes root </> "current") "???"
            )
        ]
        \(what, damage) ->
            it ("MG16 " <> what <> "仮想帳簿は開かず、正本に切り替えない。正本には戻せる") $
                withApprovalBook \given -> do
                    (i, opened) <- simulated given
                    let
                        files = commitFiles (approvalRoot given) i
                    previousFiles <- files
                    once <- record opened
                    newFiles <- files
                    middle <- case filter (`notElem` previousFiles) newFiles of
                        [file] -> pure file
                        _ -> fail "expected one new sandbox commit"
                    twice <- record once
                    case openedSource twice of
                        InSandbox sandbox -> length (sandboxTxs sandbox) `shouldBe` 2
                        Canonical -> fail "not in a sandbox"
                    () <- damage (approvalRoot given) i middle
                    reopened given >>= (`shouldSatisfy` either (const True) (const False)) . fmap openedTips
                    leaveSandbox (approvalRoot given) >>= accepted
                    back <- reopened given >>= accepted
                    openedSource back `shouldBe` Canonical
                    openedTips back `shouldBe` openedTips (approvalBook given)
    it "FR-MGT-008 読めない仮想帳簿も一覧に残り、破棄できる" $
        withApprovalBook \given -> do
            (i, _) <- simulated given
            files <- commitFiles (approvalRoot given) i
            for_ files \file -> BS.writeFile file "???"
            listed <- listSandboxes (approvalBook given) >>= accepted
            [(j, either (const False) (const True) book) | (j, book) <- listed] `shouldBe` [(i, False)]
            discardSandboxBook (approvalBook given) i >>= accepted
            listSandboxes (approvalBook given) >>= accepted >>= (`shouldBe` 0) . length
            openedSelection (approvalRoot given) `shouldReturn` Right Nothing
            listDirectory (approvalRoot given </> ".owl" </> "tmp") `shouldReturn` []
    it "9.5.1 別に開いた仮想帳簿が先に記録していれば、後の記録を断る" $
        withApprovalBook \given -> do
            (_, opened) <- simulated given
            _ <- record opened
            result <- runUseCase opened (\env st -> recordTransaction env st purchase)
            case () <$ result of
                Left (NotSaved (Stale _ _)) -> pure ()
                other -> expectationFailure ("not refused as stale: " <> show other)
    it "FR-MGT-008 破棄した仮想帳簿には記録できず、ほかの仮想帳簿は残る" $
        withApprovalBook \given -> do
            (i, opened) <- simulated given
            (j, _) <- simulated given
            discardSandboxBook (approvalBook given) i >>= accepted
            result <- runUseCase opened (\env st -> recordTransaction env st purchase)
            (() <$ result) `shouldBe` Left (NotSaved (SandboxMissing i))
            fmap (sort . map fst) (listSandboxes (approvalBook given) >>= accepted) `shouldReturn` [j]
            openedSelection (approvalRoot given) `shouldReturn` Right (Just j)
    it "FR-MGT-008 名前のない仮想帳簿は作らない" $
        withApprovalBook \given -> do
            base <- lastOf "the tips" (openedTips (approvalBook given))
            createSandboxBook (approvalBook given) "  " base
                >>= (`shouldBe` Left (SandboxRefused BlankSandboxName))
            openedSelection (approvalRoot given) >>= (`shouldSatisfy` not . either (const True) isJust)
    where
        phoneCeremony organization digest candidates = case candidates of
            (actor, credential) : _ -> do
                evidence <- makeEvidence organization digest True
                pure
                    $ maybe (Left PasskeyCredentialInvalid) (Right . (actor,))
                    $ verifyEvidenceAssertion
                        organization
                        digest
                        actor
                        (credentialId credential)
                        (credentialKey credential)
                        evidence
            [] -> pure (Left PasskeyCredentialInvalid)
