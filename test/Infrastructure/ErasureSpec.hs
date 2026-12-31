{- | 抹消の宣言と、実体の削除（設計書 9.15.4、FR-RET-004）：宣言した時点でどこにも出さず、有効な端末のすべてが
宣言を受け取ったと確かめてから消すことを、三台の端末で確かめる。
-}
module Infrastructure.ErasureSpec (spec) where

import Data.Either (isLeft, isRight)
import Data.Foldable (for_, toList, traverse_)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (addGregorianYearsClip, toGregorian)
import Data.Time.Clock (getCurrentTime, utctDay)
import Eyrie (localStore)
import System.Directory (createDirectoryIfMissing, doesFileExist, listDirectory)
import System.FilePath ((</>))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Eyrie qualified

import Application.Command.Chart.AddAccount (addAccount)
import Application.Command.Journal.CreateDraftJournal (createDraftJournal)
import Application.Command.Run (commitCommands)
import Application.Port.Chart.AddAccount (AddAccountRequest (..))
import Application.Port.Evidence.RedactOriginal (RedactOriginalRequest (..))
import Application.Port.Journal.CreateDraftJournal (CreateDraftJournalRequest (..))
import Application.Port.Resolve.Reference (displayEvidenceIn)
import Domain.Book hiding (createBook)
import Domain.Book.Context (findUsableLocations)
import Domain.Book.RedactionScope
    ( declaredValues
    , lastUsedOn
    )
import Domain.LegalRule (LegalRuleCommand (AdoptRuleSet))
import Domain.OriginalErasure (evidenceIsErased, pendingLocations, sealId, sealsOf)
import Domain.Period.FiscalYear (FiscalYearId (..))
import Domain.Redaction (RedactableValue (..), RedactionCommand (..))
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Id (Id (..))
import Domain.Storage (findActiveLocationsOf, locationInput, locationStorage)
import Domain.Taxpayer (PeriodProfile (..))
import Infrastructure.Crypto.KeyStore (KeyStore (..))
import Infrastructure.Lineage.Chronicle (Chronicle (commitIds))
import Infrastructure.Lineage.Exchange (greeting)
import Infrastructure.Lineage.OriginalErasure (recordPeerReceipt)
import Infrastructure.Lineage.Recording (OpenLineage (..))
import Infrastructure.OpenBook
import Infrastructure.OpenBook.Session.Lineage (deskFor, recordFolder)
import Interface.Catalog.Language (Language (Japanese))
import Interface.Cli.Listing (Listing (EvidenceLocations))
import Interface.Controller.Book.Listing (runListing)
import Support.AppFixtures (draftRequest)
import Support.ApprovalBook (accepted)
import Support.Commands (said)
import Support.Devices
import Support.Fixtures (expectJust, lastOf, mkId, reason)
import Support.Rules (bundledRules)
import Support.TaxpayerFixtures (individualProfile)

import Domain.Evidence qualified as E
import Domain.Preservation qualified as P
import Domain.Taxpayer qualified as Taxpayer
import Infrastructure.OpenBook qualified as Open


secret :: Text
secret = "山田花子から買った消耗品"


shownIn :: OpenBook -> Bool
shownIn book = needle `T.isInfixOf` T.show (openedState book)
    where
        -- 'show' は日本語を数値で書く
        needle = T.dropAround (== '"') (T.show secret)


-- | この端末のファイルに、宣言した値が残っているか。
inFiles :: Device -> IO Bool
inFiles d = do
    book <- open d
    OpenLineage r _ <- expectJust "a record" (openedLineage book)
    chronicle <- expectJust "a chronicle" (openedChronicle book)
    let
        slots =
            [ (tx, n)
            | (tx, ns) <- Map.toList (declaredValues (map snd (openedTxHistory book)))
            , n <- Set.toList ns
            ]
    present <-
        traverse
            ( \(tx, n) -> do
                commit <- expectJust "a declared commit" (Map.lookup tx (commitIds chronicle))
                Eyrie.readValue r (Eyrie.ValueRef commit n) >>= \case
                    Right (Eyrie.Present _) -> pure True
                    Right Eyrie.Erased -> pure False
                    _ -> fail "declared value is missing or unreadable"
            )
            slots
    pure (or present)


holdsOf :: Device -> IO [[ErasureHold]]
holdsOf d = map snd <$> (open d >>= pendingRedactions)


awaiting :: [Device] -> [ErasureHold]
awaiting = \case
    d : ds -> [AwaitsDevices (Id . devicePeer <$> fromSorted (d :| ds))]
    [] -> []
    where
        fromSorted (x :| xs) = foldr insertDevice (x :| []) xs
        insertDevice y (z :| zs)
            | devicePeer y < devicePeer z = y :| z : zs
            | otherwise = z :| toList' y zs
        toList' y zs =
            takeWhile ((< devicePeer y) . devicePeer) zs <> [y] <> dropWhile ((< devicePeer y) . devicePeer) zs


-- | @from@ の記録と、続けて最新の目録を @to@ に届ける。
synchronise :: Device -> Device -> IO ()
synchronise from to = do
    deliver id from to
    deliver id to from


-- | 相手が Seal を受け取った後の挨拶を、実際の同期ハンドラーと同じ形で記録する。
recordErasureReceipt :: Device -> Device -> IO ()
recordErasureReceipt from to = do
    local <- open from
    remote <- open to
    book <- expectJust "a book" (openedRepository local)
    lineage <- expectJust "a record" (openedLineage local)
    chronicle <- expectJust "a chronicle" (openedChronicle local)
    remoteLineage <- expectJust "a remote record" (openedLineage remote)
    hello <- greeting (deskFor (deviceKeys to) (devicePeer to) book) remoteLineage >>= accepted
    _ <-
        recordPeerReceipt
            (localStore (recordFolder (deviceRoot from)))
            (deskFor (deviceKeys from) (devicePeer from) book)
            lineage
            chronicle
            (Id (devicePeer to))
            hello
            >>= accepted
    pure ()


awaitingSeal :: [Device] -> [ErasureHold]
awaitingSeal devices = [AwaitsErasureSeal peers | AwaitsDevices peers <- awaiting devices]


-- | 物理削除後、完了証明を作るときの署名鍵読込を一度だけ失敗させる。
withoutSigningKeyOnce :: KeyStore -> IO KeyStore
withoutSigningKeyOnce keys = do
    blocked <- newIORef False
    pure
        keys {
            fetchSecret = \name ->
                if "/sign" `T.isSuffixOf` T.pack name
                    then do
                        first <- atomicModifyIORef' blocked (\done -> (True, not done))
                        if first then pure (Right Nothing) else fetchSecret keys name
                    else fetchSecret keys name
            }


{- | 帳簿の保存期間を計算できる帳簿に、摘要に私的な内容を書いた下書きを記録し、三台に届けたところ。
渡すのは、摘要を抹消する操作（保存期間が十分に過ぎた日で評価する）。
-}
withDescribed
    :: (RecoveryCode -> Device -> Device -> Device -> (Device -> IO OpenBook) -> IO ()) -> IO ()
withDescribed run = withThree \code owner second third -> do
    today <- utctDay <$> getCurrentTime
    rules <- bundledRules
    let
        (year, _, _) = toGregorian today
    -- 記録した日と、下書きの会計日（2027 年）のどちらの保存期間も計算できるようにする
    profiles <-
        traverse
            (fmap (\p -> p {profileFiscalYear = FiscalYearId "FY2027"}) . individualProfile)
            (Set.toList (Set.fromList [2027, year, year + 1]))
    session <- open owner
    (ready, _) <-
        runUseCase
            session
            ( \env st ->
                commitCommands env st $
                    WriteLegalRules (AdoptRuleSet rules)
                        :| WriteTaxpayer
                            (Taxpayer.RegisterTaxpayer (mkId 901) (Taxpayer.TaxpayerInput "山田太郎" Nothing Taxpayer.JP))
                        : map (WriteTaxpayer . Taxpayer.RecordPeriodProfile) profiles
            )
            >>= accepted
    (drafted, _) <-
        runUseCase
            ready
            (\env st -> createDraftJournal env st draftRequest {cjDescription = secret})
            >>= accepted
    tx <- lastOf "the tip" (openedTips drafted)
    value <-
        expectJust "the description" $
            lookup "description" [(recordedField v, v) | v <- recordedValues drafted tx]
    for_ [second, third] (synchronise owner)
    let
        redactable =
            RedactableValue
                tx
                (recordedNumber value)
                (recordedEvent value)
                (recordedField value)
                (lastUsedOn today (openedTxHistory drafted) tx (recordedBy value))
                []
        redacting d = do
            opened <- open d
            (saved, _) <-
                runUseCase
                    opened
                    ( \env st ->
                        commitCommands
                            env
                            st
                            (Redact (RedactValues (redactable :| []) (reason "本人の求め") (addGregorianYearsClip 30 today)) :| [])
                    )
                    >>= accepted
            reopenBook saved >>= accepted
    run code owner second third redacting


spec :: Spec
spec = describe "9.15.4 FR-RET-004 宣言した抹消の実体は、すべての端末が宣言を受け取ってから消す" $ do
    it
        "hides a book entry everywhere at once, and keeps it in the file while a device has not received it"
        $ withDescribed \_ owner second third redacting -> do
            shownIn <$> open owner `shouldReturn` True
            hidden <- redacting owner
            shownIn hidden `shouldBe` False
            reopened <- open owner
            shownIn reopened `shouldBe` False
            reportProblems (openedReport reopened) `shouldBe` []
            inFiles owner `shouldReturn` True
            now <- getCurrentTime
            checked <- Open.checkBook (deviceKeys owner) (devicePeer owner) now (deviceRoot owner) >>= accepted
            pendingRedactions reopened `shouldReturn` checkedPending checked
            holdsOf owner `shouldReturn` [awaiting [second, third]]
            -- 受け取った端末でも、すぐに出なくなる
            deliver id owner second
            shownIn <$> open second `shouldReturn` False
            inFiles second `shouldReturn` True
    it "erases it as soon as the last device shows that it received the declaration" $
        withDescribed \_ owner second third redacting -> do
            _ <- redacting owner
            for_ [second, third] (deliver id owner)
            deliver (take 1) second owner
            holdsOf owner `shouldReturn` [awaiting [third]]
            inFiles owner `shouldReturn` True
            deliver (take 1) third owner
            inFiles owner `shouldReturn` False
            holdsOf owner `shouldReturn` []
            shownIn <$> open owner `shouldReturn` False
            -- ほかの端末も、それぞれ残りの端末の受け取りを確かめてから消す
            holdsOf second `shouldReturn` [awaiting [third]]
            deliver id third second
            holdsOf second `shouldReturn` []
            inFiles second `shouldReturn` False
    it "stops waiting for a device once it is revoked" $
        withDescribed \code owner second third redacting -> do
            _ <- redacting owner
            synchronise owner second
            deliver (take 1) second owner
            inFiles owner `shouldReturn` True
            session <- open owner
            _ <- revokeWithRotation session (Id (devicePeer third)) lost Nothing code >>= accepted
            holdsOf owner `shouldReturn` []
            inFiles owner `shouldReturn` False
    it "keeps waiting while a device refers to records that have not arrived here" $
        withDescribed \_ owner second third redacting -> do
            _ <- redacting owner
            for_ [second, third] (deliver id owner)
            record second
            deliver (take 1) third owner
            deliver (take 1) second owner
            holdsOf owner `shouldReturn` [awaiting [second]]
            inFiles owner `shouldReturn` True
            deliver id second owner
            holdsOf owner `shouldReturn` []
            inFiles owner `shouldReturn` False
    it
        "does not count a witness signed before the declaration, and waits until parallel records are merged"
        $ withDescribed \_ owner second third redacting -> do
            for_ [second, third] \d -> deliver (take 1) d owner
            record second
            _ <- redacting owner
            holdsOf owner `shouldReturn` [awaiting [second, third]]
            deliver id second owner
            _ <- deliver (take 1) second owner
            holdsOf owner `shouldReturn` [awaiting [second, third] <> [BranchesRemain]]
            settle owner
            for_ [second, third] (synchronise owner)
            traverse_ (\d -> deliver (take 1) d owner) [second, third]
            holdsOf owner `shouldReturn` []
            inFiles owner `shouldReturn` False
            listQuarantine (deviceRoot owner) `shouldReturn` []
    for_ [True, False] \keepObligation ->
        it
            ( "keeps the original erased after resolving a concurrent obligation, keep obligation: "
                <> show keepObligation
            )
            $ withThree \_ owner second third -> do
                session <- open owner
                let
                    file = deviceRoot owner <> "-input.pdf"
                    disk = deviceRoot owner <> "-disk"
                createDirectoryIfMissing True disk
                BS.writeFile file "PDF bytes"
                (imported, key) <- importOriginal session disk file E.Invoice E.noDocumentFields >>= accepted
                (classified, _) <-
                    runUseCase
                        imported
                        ( \env st ->
                            commitCommands
                                env
                                st
                                (WritePreservation (P.ClassifyEvidence key (Just (P.NonStatutoryReference, reason "控え"))) :| [])
                        )
                        >>= accepted
                for_ [second, third] (synchronise owner)
                evidence <- expectJust "the evidence" (E.findEvidence key (bookEvidence (openedState classified)))
                storage <-
                    lastOf
                        "the storage"
                        [ locationStorage (locationInput l)
                        | l <- findActiveLocationsOf key (bookStorage (openedState classified))
                        ]
                let
                    request = RedactOriginalRequest (displayEvidenceIn (bookEvidence (openedState classified)) key) "本人の求め"
                    redactIn book = redactOriginalFile book disk True evidence request >>= accepted
                    files = Set.fromList <$> listDirectory disk
                let
                    archive = deviceRoot owner <> "-archive"
                    restored = deviceRoot owner <> "-restored"
                createDirectoryIfMissing True archive
                now <- getCurrentTime
                backup <-
                    backupBook (deviceKeys owner) (deviceRoot owner) (devicePeer owner) archive now >>= accepted
                before' <- files
                Set.size before' `shouldBe` 1
                redactIn classified >>= \case
                    RedactionWaiting saved holds -> do
                        toList holds `shouldBe` awaiting [second, third]
                        findActiveLocationsOf key (bookStorage (openedState saved)) `shouldBe` []
                    _ -> expectationFailure "not waiting"
                files `shouldReturn` before'
                locked <- open owner
                readLocalOriginal locked disk key `shouldReturn` Nothing
                -- 残っているファイルを見つけても、所在として登録し直せない
                recordDiscoveredLocation locked key storage "anywhere" (E.contentHash evidence)
                    >>= (`shouldBe` True) . isLeft
                for_ [second, third] (synchronise owner)
                files `shouldReturn` before'
                received <- open owner
                redactIn received >>= \case
                    RedactionWaiting _ holds -> toList holds `shouldBe` awaitingSeal [second, third]
                    _ -> expectationFailure "deletion started before every peer received the seal"
                files `shouldReturn` before'
                for_ [second, third] (deliver id owner)
                for_ [second, third] (recordErasureReceipt owner)
                ready <- open owner
                -- 封印前のバックアップには所在が残り、ディスクにもまだ実物がある。
                _ <- restoreBook (deviceKeys owner) (backupPath backup) restored (devicePeer owner) >>= accepted
                rolledBack <- open (owner {deviceRoot = restored})
                findActiveLocationsOf key (bookStorage (openedState rolledBack)) `shouldSatisfy` (not . null)
                readLocalOriginal rolledBack disk key `shouldReturn` Nothing
                files `shouldReturn` before'
                brokenKeys <- withoutSigningKeyOnce (openedKeys ready)
                redactIn (ready {openedKeys = brokenKeys}) >>= \case
                    RedactionDone _ results -> map (isLeft . snd) results `shouldBe` [True]
                    _ -> expectationFailure "expected the completion proof to fail after deletion"
                files `shouldReturn` Set.empty
                retry <- open owner
                redactIn retry >>= \case
                    RedactionDone _ results -> map (isRight . snd) results `shouldBe` [True]
                    _ -> expectationFailure "not recovered after completion proof retry"
                files `shouldReturn` Set.empty
                doesFileExist (disk </> "missing") `shouldReturn` False
                -- 完了の証明は通常の履歴と独立に伝わる。再送しても増えない。
                for_ [second, third, second] (synchronise owner)
                let
                    proofs device = bookOriginalErasure . openedState <$> open device
                final <- proofs owner
                case sealsOf final of
                    [seal] -> pendingLocations (sealId seal) final `shouldBe` []
                    _ -> expectationFailure "expected one irreversible seal"
                for_ [second, third] \device -> do
                    receivedProof <- proofs device
                    sealsOf receivedProof `shouldBe` sealsOf final
                    evidenceIsErased key receivedProof `shouldBe` True
                    for_ (sealsOf final) \seal -> pendingLocations (sealId seal) receivedProof `shouldBe` []
                -- 古い控えに残る所在に同じ内容を戻しても、再公開しない。
                for_ before' \name -> BS.writeFile (disk </> name) "PDF bytes"
                obsolete <- open (owner {deviceRoot = restored})
                readLocalOriginal obsolete disk key `shouldReturn` Nothing
                recordDiscoveredLocation obsolete key storage "copy.pdf" (E.contentHash evidence)
                    >>= (`shouldBe` True) . isLeft
                -- 宣言前の帳簿から別の端末が保存義務を登録する。
                let
                    branch = second {deviceRoot = deviceRoot second <> "-restored"}
                _ <-
                    restoreBook (deviceKeys second) (backupPath backup) (deviceRoot branch) (devicePeer second)
                        >>= accepted
                earlier <- open branch
                rules <- bundledRules
                profile <- individualProfile 2027
                let
                    write book commands = fst <$> (runUseCase book (\env st -> commitCommands env st commands) >>= accepted)
                registered <-
                    write
                        earlier
                        ( WriteLegalRules (AdoptRuleSet rules)
                            :| [ WriteTaxpayer
                                    (Taxpayer.RegisterTaxpayer (mkId 901) (Taxpayer.TaxpayerInput "山田太郎" Nothing Taxpayer.JP))
                               , WriteTaxpayer (Taxpayer.RecordPeriodProfile profile)
                               ]
                        )
                updated <- write registered (WritePreservation (P.ClassifyEvidence key Nothing) :| [])
                obligated <-
                    write
                        updated
                        ( WritePreservation
                            ( P.EstablishObligation
                                (mkId 902)
                                key
                                (profilePeriod profile)
                                (P.ObligationInput P.OtherDocuments (Just (utctDay now)) (Just True) Nothing)
                            )
                            :| []
                        )
                originalTip <- open owner >>= lastOf "erasure tip" . openedTips
                otherTip <- lastOf "obligation tip" (openedTips obligated)
                deliver id branch owner
                let
                    keep = if keepObligation then otherTip else originalTip
                _ <-
                    resolveConflict
                        (deviceKeys owner)
                        (deviceRoot owner)
                        (devicePeer owner)
                        (deviceActor owner)
                        (devicePresence owner)
                        keep
                        "保存義務を確認"
                        >>= accepted
                for_ [branch, third] (synchronise owner)
                for_ [owner, branch, third] \device -> do
                    resolved <- open device
                    let
                        state = openedState resolved
                    length (P.findObligationsOf key (bookPreservation state))
                        `shouldBe` (if keepObligation then 1 else 0)
                    sealsOf (bookOriginalErasure state) `shouldBe` sealsOf final
                    findUsableLocations key state `shouldBe` []
                    readLocalOriginal resolved disk key `shouldReturn` Nothing
                    located <-
                        runListing
                            Japanese
                            (deviceKeys device)
                            (devicePeer device)
                            (deviceRoot device)
                            (EvidenceLocations (displayEvidenceIn (bookEvidence state) key))
                    said located `shouldSatisfy` T.isInfixOf "分岐を選び直しても原本は戻りません"
    it "gives the value back when the branch without the declaration is kept" $
        withDescribed \_ owner second third redacting -> do
            first <- open owner
            _ <-
                runUseCase
                    first
                    (\env st -> addAccount env st (AddAccountRequest "5195" "自分の科目" "51" True False False False))
                    >>= accepted
            _ <- redacting owner
            other <- open second
            (added, _) <-
                runUseCase
                    other
                    (\env st -> addAccount env st (AddAccountRequest "5195" "相手の科目" "51" True False False False))
                    >>= accepted
            theirs <- lastOf "the tip" (openedTips added)
            deliver id second owner
            shownIn <$> open owner `shouldReturn` False
            _ <-
                resolveConflict
                    (deviceKeys owner)
                    (deviceRoot owner)
                    (devicePeer owner)
                    (declaredUser "owner")
                    Nothing
                    theirs
                    "続ける"
                    >>= accepted
            shownIn <$> open owner `shouldReturn` True
            holdsOf owner `shouldReturn` []
            inFiles owner `shouldReturn` True
            -- すべての端末がそろっても、外した宣言で消さない
            for_ [second, third] (synchronise owner)
            traverse_ (\d -> deliver (take 1) d owner) [second, third]
            shownIn <$> open owner `shouldReturn` True
