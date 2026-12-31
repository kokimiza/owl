{- | 記録した自由記述の値の抹消（設計書 9.15.3、DEC-031、FR-RET-004）：この端末のファイルと派生データから値が消え、
署名・TxDigest・Tx DAG・金額は変わらず、ほかの端末にも宣言とともに伝わることを、実際の帳簿で確かめる。
-}
module Infrastructure.OpenBook.RedactionSpec (spec) where

import Data.Foldable (for_)
import Data.List (partition)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import System.Directory (createDirectory, createDirectoryIfMissing, doesFileExist, listDirectory)
import System.FilePath (takeDirectory, (</>))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Eyrie qualified

import Application.Command.Actor.Manage (addCredential, registerActor)
import Application.Command.Book.CreateBook (createBook)
import Application.Command.Env (Committed (..), freshId)
import Application.Command.Journal.CreateDraftJournal (createDraftJournal)
import Application.Command.Run (commitCommands)
import Application.Port.Journal.CreateDraftJournal (CreateDraftJournalRequest (..))
import Application.Port.Resolve.Input (LineRequest (..))
import Domain.Actor (ActorClaim (Registered), ActorRole (Owner), NewCredential (..))
import Domain.Book hiding (createBook)
import Domain.Ledger.JournalEntry (findDraftEntries, journalLines, signedAmount)
import Domain.Master.Counterparty
    ( CounterpartyCommand (..)
    , CounterpartyInput (..)
    , CounterpartyRole (..)
    )
import Domain.Membership (membershipOrganization)
import Domain.Redaction (isValueRedacted)
import Domain.Shared.Actor (Actor (User), declaredUser)
import Domain.Shared.Id (Id, Kind (KTx))
import Infrastructure.Codec (TxBody (..))
import Infrastructure.Lineage.Recording (OpenLineage (..))
import Infrastructure.OpenBook
import Infrastructure.OpenBook.Session.Lineage (recordFolder)
import Infrastructure.Store.Layout (readStrict)
import Infrastructure.Store.Object
    ( decodeKnownObject
    , objectFiles
    , objectPath
    , verifiedAttestation
    , verifyObject
    , withoutValues
    )
import Infrastructure.Store.Pack (packFiles, packLoose, packedBytes)
import Infrastructure.Store.RecordCopy (recordCopyPath)
import Infrastructure.Store.Tx
    ( StoredBook (..)
    , StoredTx (..)
    , appendKnown
    , loadBook
    , loadBookFull
    , pendingErasures
    )
import Infrastructure.Sync.Store
import Support.AppFixtures (createRequest, draftRequest)
import Support.Fixtures (expectJust, expectRight, lastOf)
import Support.PasskeyFixture (makeEvidence, testCredentialId, testPublicKey)
import Support.Store (memoryKeyStore, otherPeer, testPeer)
import Support.TempDir (withTempDir)

import Infrastructure.OpenBook.Session.UseCase.Prepare qualified as Prepare


secret :: Text
secret = "山田花子に頼まれた分"


data Fixture = Fixture {
    fixtureKeys :: KeyStore
    , fixtureRoot :: FilePath
    , fixtureCopy :: FilePath
    -- ^ 帳簿を作った直後の写し（別の端末の帳簿の代わり）
    , fixtureBook :: OpenBook
    }


-- | 下書きの仕訳の明細のメモに私的な内容を書いた帳簿。
withBook :: (Fixture -> IO a) -> IO a
withBook = withDraft True


-- | 旧形式のオブジェクト、Pack、検証の証明を直接操作する試験用。
withStoredBook :: (Fixture -> IO a) -> IO a
withStoredBook = withDraft False


withDraft :: Bool -> (Fixture -> IO a) -> IO a
withDraft lineage use = withTempDir \dir -> do
    let
        root = dir </> "book"
        copy = dir </> "copy"
    createDirectory root
    createDirectory (dir </> "backup")
    keys <- memoryKeyStore
    let
        blank = expectRight "an empty book" =<< openBook keys testPeer (declaredUser "owner") root
    initial <-
        if lineage
            then do
                opened <- blank
                code <- newRecoveryCode
                expectRight "a prepared book" =<< prepareBook opened code
            else do
                _ <- expectRight "an initialized store" =<< initializeBook keys root testPeer (const (pure True))
                blank
    (created, _) <-
        expectRight "a book" =<< runUseCase initial (\env st -> createBook env st createRequest)
    backup <-
        expectRight "a backup"
            =<< backupBook keys root testPeer (dir </> "backup") (UTCTime (fromGregorian 2027 1 1) 0)
    _ <- expectRight "a restored copy" =<< restoreBook keys (backupPath backup) copy testPeer
    (book, _) <-
        expectRight "a draft" =<< runUseCase created (\env st -> createDraftJournal env st noted)
    use (Fixture keys root copy book)
    where
        noted = draftRequest {cjLines = [line {lrMemo = Just secret} | line <- cjLines draftRequest]}


-- | 最後の Tx の、明細のメモの値（2 行）。
memosOf :: OpenBook -> IO (Id 'KTx, NonEmpty RecordedValue)
memosOf book = do
    tx <- lastOf "the tip" (openedTips book)
    case [v | v <- recordedValues book tx, recordedField v == "jlMemo"] of
        v : vs -> pure (tx, v :| vs)
        [] -> fail "no memo"


reload :: Fixture -> IO StoredBook
reload f = expectRight "the book" =<< loadBook (fixtureKeys f) (fixtureRoot f) testPeer


reopen :: Fixture -> FilePath -> IO OpenBook
reopen f root = expectRight "the book" =<< openBook (fixtureKeys f) testPeer (declaredUser "owner") root


objectFileOf :: FilePath -> StoredBook -> Id 'KTx -> IO FilePath
objectFileOf root stored tx = objectPath root . stxObject <$> expectJust "the stored Tx" (Map.lookup tx (storedTxs stored))


shown :: Show a => a -> Text
shown = T.pack . show


-- | 'show' は日本語を数値で書くので、比べる側も同じ形にする。
secretShown :: Text
secretShown = T.dropAround (== '"') (shown secret)


-- | 正本のファイルを、手順を通さずに書き換える（値だけを消す）。
strip :: Fixture -> FilePath -> StoredBook -> Id 'KTx -> [Int] -> IO ()
strip f root stored tx slots = do
    file <- objectFileOf root stored tx
    book <- expectJust "the book ID" (storedBookId stored)
    bytes <- readStrict file
    erased <-
        expectRight "the object without the values"
            =<< withoutValues (fixtureKeys f) testPeer book (Set.fromList slots) bytes
    LBS.writeFile file erased


spec :: Spec
spec = describe "Infrastructure.OpenBook.Redaction" $ do
    describe "9.15.3 DEC-031 この端末の値の抹消" $ do
        it "reads redactable values from the Eyrie chronicle" $ withBook \f -> do
            (tx, memos) <- memosOf (fixtureBook f)
            let
                values = recordedValues (fixtureBook f) tx
            map recordedText values `shouldBe` [Just "消耗品の購入", Just secret, Just secret]
            map recordedField values `shouldBe` ["description", "jlMemo", "jlMemo"]
            map recordedNumber values `shouldBe` [0, 1, 2]
            map recordedNumber (NE.toList memos) `shouldBe` [1, 2]
        for_ [False, True] \packed ->
            it
                ( if packed
                    then "rewrites the Eyrie pack containing the erased text"
                    else "rewrites the Eyrie commit containing the erased text"
                )
                $ withBook \f -> do
                    let
                        original = fixtureBook f
                        root = fixtureRoot f
                        folder = recordFolder root </> if packed then "packs" else "commits"
                        contents = listDirectory folder >>= traverse (readStrict . (folder </>))
                        amounts = map (map signedAmount . journalLines) . findDraftEntries . bookLedger . openedState
                    (tx, memos) <- memosOf original
                    OpenLineage r _ <- expectJust "Eyrie record" (openedLineage original)
                    if packed
                        then do
                            _ <- expectRight "pack" =<< Eyrie.pack r
                            pure ()
                        else pure ()
                    prior <- contents
                    prior `shouldSatisfy` (not . null)
                    current <- reopen f root
                    shown (openedState current) `shouldSatisfy` T.isInfixOf secretShown
                    Right (ValuesErased saved []) <- redactRecordedValues current True memos "本人の求め"
                    remaining <- contents
                    length (filter (`notElem` remaining) prior) `shouldBe` 1
                    again <- reopen f root
                    for_ [saved, again] \b -> do
                        shown (openedState b) `shouldSatisfy` (not . T.isInfixOf secretShown)
                        map recordedText (recordedValues b tx) `shouldBe` [Just "消耗品の購入", Nothing, Nothing]
                        Map.lookup tx (openedHistory b) `shouldBe` Map.lookup tx (openedHistory original)
                        amounts b `shouldBe` amounts original
                        pendingRedactions b `shouldReturn` []
        it "changes nothing without the confirmation" $ withBook \f -> do
            (_, memos) <- memosOf (fixtureBook f)
            let
                before' = fixtureBook f
            redactRecordedValues (fixtureBook f) False memos "本人の求め" >>= \case
                Right ValuesPlanned -> pure ()
                _ -> expectationFailure "not planned"
            unchanged <- reopen f (fixtureRoot f)
            openedHistory unchanged `shouldBe` openedHistory before'
            openedState unchanged `shouldBe` openedState before'
        it
            "erases the text from the file, the state and the caches, and keeps the signature, the TxDigest and the amounts"
            $ withStoredBook \f -> do
                (tx, memos) <- memosOf (fixtureBook f)
                original <- reload f
                -- 前提：消す前は、読み込んだ状態に値がある
                shown (storedState original) `shouldSatisfy` T.isInfixOf secretShown
                book <-
                    redactRecordedValues (fixtureBook f) True memos "本人の求め" >>= \case
                        Right (ValuesErased b _) -> pure b
                        _ -> fail "not erased"
                shown (openedState book) `shouldSatisfy` (not . T.isInfixOf secretShown)
                shown (openedState book) `shouldSatisfy` T.isInfixOf "REDACTED"
                -- 署名を検証し直しても、キャッシュから読んでも、全件を再生しても同じ
                again <- reload f
                full <- expectRight "a full replay" =<< loadBookFull (fixtureKeys f) (fixtureRoot f) testPeer
                for_ [again, full] \stored -> do
                    shown (storedState stored) `shouldSatisfy` (not . T.isInfixOf secretShown)
                    reportProblems (storedReport stored) `shouldBe` []
                    pendingErasures stored `shouldSatisfy` null
                    (stxDigest <$> Map.lookup tx (storedTxs stored))
                        `shouldBe` (stxDigest <$> Map.lookup tx (storedTxs original))
                amountsOf again `shouldBe` amountsOf original
                length (amountsOf original) `shouldBe` 1
                -- 記録には、誰の求めで何を消したかが残る
                for_ memos \v ->
                    isValueRedacted tx (recordedNumber v) (bookRedactions (openedState book)) `shouldBe` True
                -- 消した値は一覧では抹消済みと示し、ほかの値は残る
                map recordedText [v | v <- recordedValues book tx, recordedField v == "jlMemo"]
                    `shouldBe` [Nothing, Nothing]
                [recordedText v | v <- recordedValues book tx, recordedField v == "description"]
                    `shouldBe` [Just "消耗品の購入"]
        it "9.14 restores a backup taken after the erasure as a sound book, with the values still erased" $ withBook \f -> do
            (tx, memos) <- memosOf (fixtureBook f)
            _ <- redactRecordedValues (fixtureBook f) True memos "本人の求め"
            let
                dir = takeDirectory (fixtureRoot f)
                restored = dir </> "restored"
            backup <-
                expectRight "a backup"
                    =<< backupBook
                        (fixtureKeys f)
                        (fixtureRoot f)
                        testPeer
                        (dir </> "backup")
                        (UTCTime (fromGregorian 2027 6 1) 0)
            _ <-
                expectRight "a restored book" =<< restoreBook (fixtureKeys f) (backupPath backup) restored testPeer
            book <- reopen f restored
            reportProblems (openedReport book) `shouldBe` []
            [recordedText v | v <- recordedValues book tx, recordedField v == "jlMemo"]
                `shouldBe` [Nothing, Nothing]
        it "erases only the chosen value, and shows where the same text remains" $ withBook \f -> do
            (_, first' :| rest) <- memosOf (fixtureBook f)
            sameTexts (fixtureBook f) (first' :| []) `shouldBe` rest
            redactRecordedValues (fixtureBook f) True (first' :| []) "本人の求め" >>= \case
                Right (ValuesErased b _) -> do
                    values <- recordedValues b <$> pure (recordedIn first')
                    map recordedText [v | v <- values, recordedField v == "jlMemo"] `shouldBe` [Nothing, Just secret]
                _ -> expectationFailure "not erased"
        it "E-PRS-002 refuses a book entry while the retention of the books cannot be shown to have passed" $
            withBook \f -> do
                (tx, _) <- memosOf (fixtureBook f)
                description <-
                    expectJust
                        "the description"
                        (lookup "description" [(recordedField v, v) | v <- recordedValues (fixtureBook f) tx])
                redactRecordedValues (fixtureBook f) True (description :| []) "本人の求め" >>= \case
                    Left (Refused _) -> pure ()
                    _ -> expectationFailure "not refused"
        it "finishes the erasure at the next opening when it was interrupted after the declaration" $ withStoredBook \f -> do
            (tx, memos) <- memosOf (fixtureBook f)
            stored <- reload f
            file <- objectFileOf (fixtureRoot f) stored tx
            withText <- readStrict file
            _ <- redactRecordedValues (fixtureBook f) True memos "本人の求め"
            -- 宣言だけが残り、値が消えていない状態に戻す（中断、または古い写しへの差し替え）
            LBS.writeFile file (LBS.fromStrict withText)
            interrupted <- reload f
            pendingErasures interrupted `shouldSatisfy` ((== [tx]) . map (txId . bodyHeaderOf . fst))
            book <- reopen f (fixtureRoot f)
            shown (openedState book) `shouldSatisfy` (not . T.isInfixOf secretShown)
            readStrict file >>= (`shouldNotBe` withText)
        it "9.5.4 erases a value from a pack, and leaves no copy of it in any pack" $ withStoredBook \f -> do
            (tx, memos) <- memosOf (fixtureBook f)
            before' <- reload f
            objectId <- stxObject <$> expectJust "the stored Tx" (Map.lookup tx (storedTxs before'))
            packLoose 1 (fixtureRoot f) `shouldReturn` True
            objectFiles (fixtureRoot f) `shouldReturn` []
            oldPacks <- packFiles (fixtureRoot f)
            withText <- expectJust "the packed object" =<< packedBytes (fixtureRoot f) objectId
            packed <- reopen f (fixtureRoot f)
            _ <- expectRight "the erasure" =<< redactRecordedValues packed True memos "本人の求め"
            again <- reload f
            shown (storedState again) `shouldSatisfy` (not . T.isInfixOf secretShown)
            reportProblems (storedReport again) `shouldBe` []
            pendingErasures again `shouldSatisfy` null
            Map.keys (storedTxs again) `shouldSatisfy` ((== Map.size (storedTxs before') + 1) . length)
            for_ (Map.toList (storedTxs before')) \(t, old) ->
                (stxDigest <$> Map.lookup t (storedTxs again)) `shouldBe` Just (stxDigest old)
            contents <- traverse readStrict =<< packFiles (fixtureRoot f)
            contents `shouldSatisfy` (not . null)
            contents `shouldSatisfy` all (not . BS.isInfixOf withText)
            packFiles (fixtureRoot f) >>= (`shouldSatisfy` (/= oldPacks))
        it "9.5.4 finds the value again when the erasure stopped before the old pack was removed" $ withStoredBook \f -> do
            (tx, memos) <- memosOf (fixtureBook f)
            _ <- packLoose 100 (fixtureRoot f)
            stored <- reload f
            _ <- packLoose (Map.size (storedTxs stored)) (fixtureRoot f)
            old <- packFiles (fixtureRoot f) >>= traverse (\p -> (p,) <$> readStrict p)
            old `shouldSatisfy` (not . null)
            packed <- reopen f (fixtureRoot f)
            _ <- expectRight "the erasure" =<< redactRecordedValues packed True memos "本人の求め"
            -- 新しい Pack を書いた後、元の Pack を消す前に止まった状態
            for_ old \(p, bytes) -> BS.writeFile p bytes
            interrupted <- reload f
            pendingErasures interrupted `shouldSatisfy` ((== [tx]) . map (txId . bodyHeaderOf . fst))
            book <- reopen f (fixtureRoot f)
            shown (openedState book) `shouldSatisfy` (not . T.isInfixOf secretShown)
            packFiles (fixtureRoot f) >>= (`shouldSatisfy` all (`notElem` map fst old))
        it "9.13.5 removes the copies of the replaced packs, even when it stopped before removing them" $ withStoredBook \f -> do
            (_, memos) <- memosOf (fixtureBook f)
            packLoose 1 (fixtureRoot f) `shouldReturn` True
            packed <- reopen f (fixtureRoot f)
            old <- packFiles (fixtureRoot f)
            _ <- expectRight "the erasure" =<< redactRecordedValues packed True memos "本人の求め"
            now <- packFiles (fixtureRoot f)
            let
                copyOf = recordCopyPath (fixtureRoot f)
                -- 消した値のない Pack はそのまま残り、その写しも使い続ける
                (kept, replaced) = partition (`elem` now) old
                onlyCurrent = do
                    traverse (doesFileExist . copyOf) replaced >>= (`shouldSatisfy` all not)
                    traverse (doesFileExist . copyOf) kept >>= (`shouldSatisfy` and)
            replaced `shouldSatisfy` (not . null)
            onlyCurrent
            -- Pack を置き換えた後、写しを消す前に止まった状態
            for_ replaced \p -> do
                createDirectoryIfMissing True (takeDirectory (copyOf p))
                BS.writeFile (copyOf p) "the copy of the replaced pack"
            _ <- reopen f (fixtureRoot f)
            onlyCurrent
        it "9.5.4 erases the value from both places when an object is loose and packed" $ withStoredBook \f -> do
            (tx, memos) <- memosOf (fixtureBook f)
            stored <- reload f
            file <- objectFileOf (fixtureRoot f) stored tx
            withText <- readStrict file
            _ <- packLoose (Map.size (storedTxs stored)) (fixtureRoot f)
            BS.writeFile file withText
            both <- reopen f (fixtureRoot f)
            _ <- expectRight "the erasure" =<< redactRecordedValues both True memos "本人の求め"
            readStrict file >>= (`shouldNotBe` withText)
            contents <- traverse readStrict =<< packFiles (fixtureRoot f)
            contents `shouldSatisfy` all (not . BS.isInfixOf withText)
            again <- reload f
            pendingErasures again `shouldSatisfy` null
            reportProblems (storedReport again) `shouldBe` []
        it "CHK-INT-04 reports a value that is missing without a declaration, and refuses to write" $ withStoredBook \f -> do
            (tx, _) <- memosOf (fixtureBook f)
            stored <- reload f
            strip f (fixtureRoot f) stored tx [0]
            damaged <- reopen f (fixtureRoot f)
            reportProblems (openedReport damaged) `shouldBe` [ValueMissing tx 0]
            -- 値があったときの検証の証明（TxDigest は同じ）を使わず、欠けたことをそのまま示す
            shown (openedState damaged) `shouldSatisfy` T.isInfixOf "REDACTED"
            runUseCase damaged (\env st -> createDraftJournal env st draftRequest) >>= \case
                Left (NotSaved (Unhealthy _)) -> pure ()
                _ -> expectationFailure "written"
        it "never answers from the attestation of the file before the erasure" $ withStoredBook \f -> do
            (tx, _) <- memosOf (fixtureBook f)
            stored <- reload f
            repository <- expectJust "the book ID" (storedBookId stored)
            file <- objectFileOf (fixtureRoot f) stored tx
            verified <-
                expectRight "the object"
                    =<< (verifyObject (fixtureKeys f) testPeer repository Nothing =<< readStrict file)
            strip f (fixtureRoot f) stored tx [0]
            readStrict file
                >>= decodeKnownObject (fixtureKeys f) testPeer repository Nothing (verifiedAttestation verified)
                >>= (`shouldSatisfy` either (const True) (const False))

    describe "9.15.3 6.25.2 パスキーの証拠と値の抹消" $ do
        it "FR-ACT-005 記録がなければ利用者登録を保存しない" $ withStoredBook \f -> do
            let
                book = fixtureBook f
            result <- runUseCase book (\env st -> registerActor env st "Alice" Owner)
            fmap (const ()) result `shouldBe` Left (NotSaved (MissingIdentity (recordFolder (fixtureRoot f))))
            reopened <- expectRight "reopen" =<< reopenBook book
            openedTips reopened `shouldBe` openedTips book

        it "proves the form that is saved: the evidence stays valid after the text of the same Tx is erased" $ withStoredBook \f -> do
            let
                initial = fixtureBook f
            registration <-
                expectRight "a registration"
                    =<< prepareUseCase initial (\env st -> registerActor env st "Alice" Owner)
            (registered, owner) <- fixtureWithProofs initial registration
            org <-
                expectJust "the organization" (membershipOrganization (bookMembership (openedState registered)))
            let
                new = NewCredential testCredentialId testPublicKey "phone"
                named = CounterpartyInput "山田花子" Nothing Nothing Nothing Nothing (Customer :| [])
                -- パスキーの追加と、抹消できる値を持つ取引先の登録を一つの Tx にする
                together env st = do
                    proven <- addCredential env st owner new
                    noted <-
                        commitCommands env st (WriteCounterparty (RegisterCounterparty (freshId 1 env) named) :| [])
                    pure
                        proven {
                            committedEvents = committedEvents proven <> committedEvents noted
                            , committedState = foldl' applyEvent (committedState proven) (committedEvents noted)
                            }
                ceremony digest _ = Right . pure <$> makeEvidence org digest True
            let
                claimed = registered {openedActor = User (Registered owner)}
            provenTx <- expectRight "a proven Tx" =<< prepareConfirmed claimed Nothing ceremony together
            fmap (fmap (const ())) (saveCommitted claimed provenTx)
                `shouldReturn` Left (NotSaved (MissingIdentity (recordFolder (fixtureRoot f))))
            (book, _) <- fixtureWithProofs claimed provenTx
            stored <- expectRight "a full replay" =<< loadBookFull (fixtureKeys f) (fixtureRoot f) testPeer
            tx <- lastOf "the tip" (openedTips book)
            strip f (fixtureRoot f) stored tx [0]
            stripped <- expectRight "a full replay" =<< loadBookFull (fixtureKeys f) (fixtureRoot f) testPeer
            reportProblems (storedReport stripped) `shouldBe` [ValueMissing tx 0]

    describe "9.15.3 9.11.6 ほかの端末への伝わり方" $ do
        it "erases the values on a device that receives the declaration after the values" $ withStoredBook \f -> do
            (tx, memos) <- memosOf (fixtureBook f)
            _ <- deliver f [tx]
            shown . openedState <$> reopen f (fixtureCopy f) >>= (`shouldSatisfy` T.isInfixOf secretShown)
            declaration <- redactAll f memos
            result <- deliver f [declaration]
            map promotedCount result `shouldBe` [1]
            received <- expectRight "the copy" =<< loadBook (fixtureKeys f) (fixtureCopy f) testPeer
            -- 開き直す前に、受け取った時点で消えている
            pendingErasures received `shouldSatisfy` null
            shown (storedState received) `shouldSatisfy` (not . T.isInfixOf secretShown)
            reportProblems (storedReport received) `shouldBe` []
        it "keeps a Tx with missing values waiting until its declaration arrives, then promotes both" $ withStoredBook \f -> do
            (tx, memos) <- memosOf (fixtureBook f)
            declaration <- redactAll f memos
            early <- deliver f [tx]
            map promotedCount early `shouldBe` [0]
            map promotionWaiting early `shouldBe` [1]
            map quarantinedReason <$> listQuarantine (fixtureCopy f) `shouldReturn` [Just AwaitingRedaction]
            late <- deliver f [declaration]
            map promotedCount late `shouldBe` [2]
            listQuarantine (fixtureCopy f) `shouldReturn` []
            copy <- reopen f (fixtureCopy f)
            reportProblems (openedReport copy) `shouldBe` []
            openedState copy `shouldBe'` f
        it "does not promote a Tx whose values were stripped and never declared" $ withStoredBook \f -> do
            (tx, _) <- memosOf (fixtureBook f)
            stored <- reload f
            strip f (fixtureRoot f) stored tx [0, 1]
            map promotedCount <$> deliver f [tx] `shouldReturn` [0]
            reportProblems . openedReport <$> reopen f (fixtureCopy f) `shouldReturn` []
        it
            "drops a copy that still has the values as a duplicate, not as an equivocation, and keeps them erased"
            $ withStoredBook \f -> do
                (tx, memos) <- memosOf (fixtureBook f)
                stored <- reload f
                file <- objectFileOf (fixtureRoot f) stored tx
                withText <- readStrict file
                _ <- redactAll f memos
                object <- expectJust "the stored Tx" (Map.lookup tx (storedTxs stored))
                receiveObject (fixtureKeys f) (fixtureRoot f) testPeer otherPeer (stxObject object) withText
                    `shouldReturn` Right (Promotion 0 0 0)
                listQuarantine (fixtureRoot f) `shouldReturn` []
                readStrict file >>= (`shouldNotBe` withText)
    where
        bodyHeaderOf = bodyHeader . stxBody
        amountsOf = map (map signedAmount . journalLines) . findDraftEntries . bookLedger . storedState
        shouldBe' actual f = do
            source <- reopen f (fixtureRoot f)
            actual `shouldBe` openedState source
        redactAll f memos =
            redactRecordedValues (fixtureBook f) True memos "本人の求め" >>= \case
                Right (ValuesErased b _) -> lastOf "the tip" (openedTips b)
                _ -> fail "not erased"
        -- 正本の Tx のファイルを、別の端末の帳簿に受信として渡す
        deliver f txs = do
            stored <- reload f
            traverse
                ( \t -> do
                    object <- expectJust "the stored Tx" (Map.lookup t (storedTxs stored))
                    bytes <- readStrict (objectPath (fixtureRoot f) (stxObject object))
                    expectRight "a promotion"
                        =<< receiveObject (fixtureKeys f) (fixtureCopy f) testPeer otherPeer (stxObject object) bytes
                )
                txs


-- | 抹消試験用に、準備したソルトと証明のまま保存オブジェクトを置く。
fixtureWithProofs :: OpenBook -> Prepared r -> IO (OpenBook, r)
fixtureWithProofs book (Prepare.Prepared seed c _) = do
    _ <-
        expectRight "fixture data"
            =<< appendKnown
                (openedKeys book)
                seed
                (openedRoot book)
                (openedPeer book)
                (openedStored book)
                (openedTips book)
                (committedTx c)
                (NE.toList (committedEvents c))
                (committedCredentialProofs c)
    opened <- expectRight "fixture book" =<< reopenBook book
    pure (opened, committedResponse c)
