{- | 二台の端末で帳簿をやり取りする（packages/eyrie/docs/design/11-owl-interplay.md 11.1）。

端末ごとに、フォルダと鍵の置き場を分ける。鍵は、封筒でしか渡らない。
-}
module Infrastructure.Lineage.ExchangeSpec (spec) where

import Control.Monad (foldM, when)
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import Data.Foldable (for_, toList, traverse_)
import Data.IORef
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8)
import Data.Time.Clock (addUTCTime)
import Data.Word (Word64)
import Eyrie hiding (Choice (..), Judged, Refusal, Standpoint (..), Trouble)
import System.Directory (listDirectory, removeFile)
import System.FilePath ((</>))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Application.Command.Chart.AddSubaccount (addSubaccount)
import Application.Command.Env (Committed (..))
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Chart.AddSubaccount (AddSubaccountRequest (..))
import Domain.Book.Step (Judged (..))
import Domain.Book.Transaction (linearize)
import Domain.Event (DomainEvent (..))
import Domain.Membership
import Domain.Shared.Id (Id (..))
import Infrastructure.Crypto.Recovery (newRecoveryCode)
import Infrastructure.Lineage.Application (txOf)
import Infrastructure.Lineage.Chronicle (Chronicle (..))
import Infrastructure.Lineage.Envelope
import Infrastructure.Lineage.Exchange
import Infrastructure.Lineage.KeyRing
import Infrastructure.Lineage.Recording
import Infrastructure.Lineage.RecoveryKey
import Infrastructure.Membership (ensurePeerKeys)
import Infrastructure.OpenBook.Peers (RecoveryUse (..), recoveryUses)
import Infrastructure.OpenBook.Session.Lineage (missingRecordKeyNames)
import Infrastructure.Store.Identity (saveIdentityWithOrganization)
import Support.AppFixtures
import Support.Fixtures
import Support.Lineage
import Support.Personnel (bytes)
import Support.Store (memoryKeyStore)
import Support.TempDir (copyDirectory, withTempDir)


-- | 一台の端末。
data Device = Device {
    place :: FilePath
    , own :: Desk
    , book :: OpenLineage
    }


-- | 書く。
says :: Device -> NonEmpty DomainEvent -> IO Device
says d events = do
    after' <- recordIn (own d) (localStore (place d)) (book d) (saying events) >>= expectRight "記録"
    pure d {book = after'}


-- | @from@ の持つものを @to@ に渡す。
gives :: Device -> Device -> IO Device
gives from to = parcelsFor from to >>= receives to >>= settles


-- | @to@ の挨拶に @from@ が返す伝文。
parcelsFor :: Device -> Device -> IO [ByteString]
parcelsFor from to = do
    hello <- greeting (own to) (book to) >>= expectRight "挨拶"
    sent <- newIORef []
    _ <-
        answering
            (own from)
            (book from)
            (deskPeer (own to))
            hello
            (\one -> modifyIORef' sent (one :))
            >>= expectRight "返事"
    reverse <$> readIORef sent


receives :: Device -> [ByteString] -> IO Device
receives to parcels = do
    got <-
        foldM
            (\b one -> receiving (own to) (localStore (place to)) b one >>= expectRight "受け取り")
            (book to)
            parcels
    pure to {book = got}


settles :: Device -> IO Device
settles d = do
    settled <- settling (own d) (localStore (place d)) (book d)
    pure d {book = settled}


-- | 互いに渡し合い、変わらなくなるまで続ける。封筒が後から届くので、一往復では足りないことがある。
swapping :: Device -> Device -> IO (Device, Device)
swapping a b = foldM once (a, b) [1 :: Int .. 3]
    where
        once (x, y) _ = do
            y' <- gives x y
            x' <- gives y' x
            pure (x', y')


-- | 同じ番号の補助科目。名前が違えば、並行した二つは合わない。
subaccount :: Made -> Word64 -> Text -> IO (NonEmpty DomainEvent)
subaccount made seed name = do
    done <-
        expectCommitted (addSubaccount (envOn seed) (created made) (AddSubaccountRequest "1012" "01" name))
    expectJust "イベント" (nonEmpty (toList (committedEvents done)))


headsOf :: OpenLineage -> Set.Set CommitId
headsOf (OpenLineage r _) = adoptedHeads (calculated r)


-- | 上限を超えて捨てた記録の数。
droppedIn :: OpenLineage -> Int
droppedIn (OpenLineage r _) = sum (fst <$> letGoBy (discarded r))


keyNames :: Device -> Set.Set KeyName
keyNames = foldMap (Map.keysSet . keyHolders) . authorities . book
    where
        authorities (OpenLineage r _) =
            [now | Just now <- map (authorityOf (calculated r)) (Set.toList (adoptedHeads (calculated r)))]


{- | 帳簿を作った端末に、ほかの端末を足す。足した端末は、フォルダの写しと自分の鍵だけを持つ。

端末の登録には、所有者のパスキーか復旧の鍵が要る。ここでは復旧の鍵を使う。
-}
withDevices :: [(PeerId, MemberRole)] -> (Made -> Device -> [Device] -> IO a) -> IO a
withDevices others act = making \made -> withTempDir \parent -> do
    let
        first' = Device (folder made) (desk made) (held made)
        expiry = addUTCTime 3600 (statedAt (saying (rotation 2 :| [])))
        Id bookRaw = deskBook (desk made)
        invites =
            [ MembershipEvent
                ( PeerInvited
                    (mkId n)
                    (deskPeer (desk made))
                    expiry
                    (hashInvitationSecret (assured (mkInvitationSecret (bytes n))))
                )
            | (n, _) <- zip [500 ..] others
            ]
    desks <-
        traverse
            ( \(peer@(Id raw), role) -> do
                keys <- memoryKeyStore
                public <- ensurePeerKeys keys bookRaw raw >>= expectRight "端末の鍵"
                pure (Desk (deskBook (desk made)) peer keys, role, public)
            )
            others
    invited <- maybe (pure first') (says first') (nonEmpty invites)
    nextCode <- newRecoveryCode
    nextKey <- newRecoveryKey
    let
        additions =
            [ MembershipEvent (PeerAdded (mkId n) (deskPeer d) signing exchange role)
            | (n, (d, role, (signing, exchange))) <- zip [500 ..] desks
            ]
    added <- case nonEmpty additions of
        Nothing -> pure (book invited)
        Just events ->
            recordIn
                (desk made)
                (localStore (folder made))
                (book invited)
                (saying events) {through = Recovering (recovery made) nextCode nextKey}
                >>= expectRight "端末の登録"
    let
        opening n (d, _, _) = do
            let
                there = parent </> show n
            copyDirectory (folder made) there
            Device there d <$> (openLineage (organization made) d (localStore there) >>= expectRight "開く")
    devices <- traverse (uncurry opening) (zip [1 :: Int ..] desks)
    act made {code = nextCode, recovery = nextKey} first' {book = added} devices


rotation :: Int -> DomainEvent
rotation = MembershipEvent . DataKeyRotated . fromIntegral


revoking :: PeerId -> NonEmpty DomainEvent
revoking peer = MembershipEvent (PeerRevoked peer (reason "紛失") Nothing) :| [rotation 2]


laptop, tablet, oldPhone :: PeerId
laptop = mkId 702
tablet = mkId 703
oldPhone = mkId 704


spec :: Spec
spec = describe "Infrastructure.Lineage.Exchange" do
    it "FR-EYR-132 同じ復旧の鍵を並行して使った二台は自分の選択を保ち、選び直せる" $
        withDevices [(laptop, Owner), (tablet, Bookkeeper), (oldPhone, Bookkeeper)] \made first' devices -> do
            second <- lastOf "二台目" (take 1 devices)
            let
                use device peer = do
                    nextCode <- newRecoveryCode
                    nextKey <- newRecoveryKey
                    let
                        statement = (saying (revoking peer)) {through = Recovering (recovery made) nextCode nextKey}
                    recorded <-
                        recordIn (own device) (localStore (place device)) (book device) statement >>= expectRight "失効"
                    pure device {book = recorded}
                tips (OpenLineage r _) = adoptedHeads (calculated r)
                rejected (OpenLineage r _) =
                    [p | Unauthorised reasons <- Map.elems (judgements (calculated r)), NotChosen p _ <- toList reasons]
                reopen device = openLineage (organization made) (own device) (localStore (place device)) >>= expectRight "開く"
            a <- use first' tablet
            b <- use second oldPhone
            (left, right) <- swapping a b
            tips (book left) `shouldBe` tips (book a)
            tips (book right) `shouldBe` tips (book b)
            reopened <- reopen left
            tips reopened `shouldBe` tips (book a)
            noticesOf reopened `shouldContain` [RecoveryDiverged]
            withTempDir \bookRoot -> do
                let
                    Id peer = deskPeer (own a)
                    uses = recoveryUses (deskStore (own a)) peer bookRoot
                copyDirectory (place left) (bookRoot </> "record")
                saveIdentityWithOrganization bookRoot (deskBook (own a)) (Just (organization made))
                listed <- uses Nothing >>= expectRight "並行した復旧の一覧"
                length listed `shouldBe` 2
                length (filter recoverySelected listed) `shouldBe` 1
                candidate <- lastOf "別の使用" (filter (not . recoverySelected) listed)
                _ <- uses (Just (recoveryId candidate)) >>= expectRight "使用を選び直す"
                confirmed <- uses Nothing >>= expectRight "選び直した後の一覧"
                map recoveryId (filter recoverySelected confirmed) `shouldBe` [recoveryId candidate]

            principal <- lastOf "使用した主体" (rejected reopened)
            chosen <- lastOf "二台目の記録" (Set.toList (tips (book b)))
            changed <-
                chooseRecovery (organization made) (own a) (localStore (place a)) principal chosen
                    >>= expectRight "選び直し"
            tips changed `shouldBe` tips (book b)
    it "FR-SYN-006 伝文が上限を1バイトでも超えたら取り込む前に断る" $
        withDevices [(laptop, Owner)] \_ phone' _ -> do
            let
                oversized = BS.replicate (limitBytes parcelLimit + 1) 0
            refused <- receiving (own phone') (localStore (place phone')) (book phone') oversized
            either show (const "受け取った") refused `shouldBe` "NotShared (NotUnderstandable (Broken BadLength))"
    it "FR-MEM-005 分かれた二台が、それぞれ失効と鍵の更新をしても、渡し合えばどちらも両方を読める" $
        withDevices [(laptop, Owner), (tablet, Bookkeeper), (oldPhone, Bookkeeper)] \_ phone' devices -> do
            second <- lastOf "二台目" (take 1 devices)
            here <- says phone' (revoking tablet)
            there <- says second (revoking oldPhone)
            Set.size (Set.difference (keyNames here) (keyNames phone')) `shouldBe` 1
            Set.disjoint
                (Set.difference (keyNames here) (keyNames phone'))
                (Set.difference (keyNames there) (keyNames second))
                `shouldBe` True
            (a, b) <- swapping here there
            stateA <- expectJust "合わせた状態" (agreedOn (book a))
            stateB <- expectJust "合わせた状態" (agreedOn (book b))
            judgedDirectory stateA `shouldBe` judgedDirectory stateB
            -- どちらの新しい鍵も、もう一方が失効させた端末に渡っている。鍵を作り直すまで、書かない
            refused <- recordIn (own a) (localStore (place a)) (book a) (saying (rotation 3 :| []))
            needed <- case refused of
                Left (NeedsNewKey events) -> pure events
                other -> fail (either show (const "使えない鍵で書けた") other)
            toList needed
                `shouldBe` [MembershipEvent (PeerRevoked oldPhone (reason "紛失") Nothing), rotation 3]
            renewed <- says a needed
            -- 続きを書くときに、二つの先端を合わせる
            wrote <- says renewed (rotation 4 :| [])
            Set.size (headsOf (book wrote)) `shouldBe` 1
            merged <- readBook (own wrote) (book wrote) >>= expectRight "統合後の履歴"
            _ <- expectRight "統合の親と追加順" (linearize (map fst (transcript merged)))
            read' <- gives wrote b
            (==) <$> stateIn (book read') <*> stateIn (book wrote) `shouldReturn` True

    it "FR-MEM-005 ほかの端末の更新を受け取った端末のフォルダから、新しい端末で復旧し、新しい鍵の記録も読める" $
        withDevices [(laptop, Owner)] \made phone' devices -> withTempDir \parent -> do
            second <- lastOf "二台目" devices
            here <- says phone' (rotation 2 :| [])
            synced <- gives here second
            let
                restored = parent </> "restored"
                Id bookRaw = deskBook (desk made)
                Id newRaw = tablet
            copyDirectory (place synced) restored
            keys <- memoryKeyStore
            (signing, exchange) <- ensurePeerKeys keys bookRaw newRaw >>= expectRight "端末の鍵"
            let
                fresh = Desk (deskBook (desk made)) tablet keys
            record <- expectJust "記録の名前" (deskRecord fresh)
            there <- toList . attachedOnes <$> (attachedTo (localStore restored) >>= expectRight "付帯物")
            opened <- lastOf "復旧の鍵" (openedRecovery record (code made) there)
            _ <- takeAddressedTo fresh there (recoveryExchange opened) >>= expectRight "鍵の取り込み"
            again <- openLineage (organization made) fresh (localStore restored) >>= expectRight "開く"
            (==) <$> stateIn again <*> stateIn (book here) `shouldReturn` True
            nextCode <- newRecoveryCode
            nextKey <- newRecoveryKey
            recovered <-
                recordIn
                    fresh
                    (localStore restored)
                    again
                    ( saying
                        ( MembershipEvent (OwnerRecovered tablet signing exchange (assured (recoveryVerifier opened)) "")
                            :| [rotation 3]
                        )
                    ) {
                        through = Recovering opened nextCode nextKey
                        }
                    >>= expectRight "復旧"
            -- 復旧した端末だけで、続きを書ける
            _ <- says (Device restored fresh recovered) (rotation 4 :| [])
            pure ()

    it "鍵の更新の後のフォルダを、その鍵をまだ持たない端末へ写しても、開ける" $
        withDevices [(laptop, Owner)] \made phone' devices -> withTempDir \parent -> do
            second <- lastOf "二台目" devices
            here <- says phone' (rotation 2 :| [])
            let
                copied = parent </> "copied"
            copyDirectory (place here) copied
            again <- openLineage (organization made) (own second) (localStore copied) >>= expectRight "開く"
            (==) <$> stateIn again <*> stateIn (book here) `shouldReturn` True

    it "FR-MEM-005 鍵の封筒が記録より後に届いても、待たせていた記録を取り込む" $
        withDevices [(laptop, Owner)] \_ phone' devices -> do
            second <- lastOf "二台目" devices
            here <- says phone' (rotation 2 :| [])
            let
                new = Set.difference (keyNames here) (keyNames phone')
                shelf = place here </> "attached"
            -- 書いた端末は、新しい鍵の封筒を作る前に止まった
            listDirectory shelf >>= traverse_ \name -> do
                sealed <- BS.readFile (shelf </> name)
                when (any ((`BS.isInfixOf` sealed) . keyNameBytes) new) (removeFile (shelf </> name))
            waited <- gives here second
            headsOf (book waited) `shouldBe` headsOf (book second)
            lackedKeys (book waited) `shouldBe` new
            missingRecordKeyNames (book waited)
                `shouldBe` map (decodeUtf8 . convertToBase Base16 . keyNameBytes) (Set.toAscList new)
            again <- settles here
            late <- gives again waited
            headsOf (book late) `shouldBe` headsOf (book here)
            lackedKeys (book late) `shouldBe` Set.empty
            missingRecordKeyNames (book late) `shouldBe` []

    it "FR-MEM-005 ほかの端末あての封筒が足りなければ、鍵を持つ端末が、受け取った後に作る" $
        withDevices [(laptop, Owner), (tablet, Bookkeeper)] \_ phone' devices -> do
            second <- lastOf "二台目" (take 1 devices)
            here <- says phone' (rotation 2 :| [])
            let
                Id bookRaw = deskBook (own second)
                Id peerRaw = laptop
                isNew to = Set.member (keyInside to) (Set.difference (keyNames here) (keyNames phone'))
                newOnes d = do
                    there <- attachedOnes <$> (attachedTo (localStore (place d)) >>= expectRight "付帯物")
                    pure (Set.fromList [to | Just to <- map addressed (toList there), isNew to])
                shelf = place here </> "attached"
            (_, exchange) <-
                ensurePeerKeys (deskStore (own second)) bookRaw peerRaw >>= expectRight "端末の鍵"
            whole <- newOnes here
            -- 書いた端末は、二台目あてのほかの封筒を作る前に止まった
            listDirectory shelf >>= traverse_ \name -> do
                sealed <- BS.readFile (shelf </> name)
                let
                    isFor to = (keyNameBytes (keyInside to) <> recipient to) `BS.isInfixOf` sealed
                when (or [isFor to | to <- toList whole, recipient to /= memberExchangeKeyBytes exchange]) $
                    removeFile (shelf </> name)
            got <- parcelsFor here second >>= receives second
            Set.size <$> newOnes got `shouldReturn` 1
            settled <- settles got
            newOnes settled `shouldReturn` whole

    it "FR-DST-009 合わない間も、自分の系列の先に書ける。相手の系列には書かない" $
        withDevices [(laptop, Owner)] \made phone' devices -> do
            second <- lastOf "二台目" devices
            here <- says phone' =<< subaccount made 31 "みずほ銀行"
            there <- says second =<< subaccount made 32 "三井住友銀行"
            (a, b) <- swapping here there
            fmap judgedDirectory (agreedOn (book a)) `shouldBe` Nothing
            for_ [(a, here, there, 33), (b, there, here, 34)] \(d, ownLine, otherLine, seed) -> do
                done <- expectCommitted (recordTransaction (envOn seed) (created made) purchase)
                events <- expectJust "イベント" (nonEmpty (toList (committedEvents done)))
                wrote <- says d events
                Set.size (headsOf (book wrote)) `shouldBe` 2
                Set.isSubsetOf (headsOf (book otherLine)) (headsOf (book wrote)) `shouldBe` True
                Set.disjoint (headsOf (book ownLine)) (headsOf (book wrote)) `shouldBe` True

    it "FR-DST-009 合わない間は、自分の系列だけを読み、ほかの系列があることを示す" $
        withDevices [(laptop, Owner)] \made phone' devices -> do
            second <- lastOf "二台目" devices
            here <- says phone' =<< subaccount made 31 "みずほ銀行"
            there <- says second =<< subaccount made 32 "三井住友銀行"
            (a, b) <- swapping here there
            for_ [(a, here, there), (b, there, here)] \(d, alone, other) -> do
                before' <- readBook (own alone) (book alone) >>= expectRight "渡す前"
                shown <- readBook (own d) (book d) >>= expectRight "合わない間"
                beyond before' `shouldBe` []
                (chronicled shown, transcript shown, writtenBy shown)
                    `shouldBe` (chronicled before', transcript before', writtenBy before')
                beyond shown `shouldBe` map txOf (Set.toList (headsOf (book other)))

    it "FR-DST-009 相手の端末を失効させて一つに戻れば、続きだけを足さずに読み直す" $
        withDevices [(laptop, Owner)] \made phone' devices -> do
            second <- lastOf "二台目" devices
            here <- says phone' =<< subaccount made 31 "みずほ銀行"
            there <- says second =<< subaccount made 32 "三井住友銀行"
            (a, _) <- swapping here there
            parted <- readBook (own a) (book a) >>= expectRight "合わない間"
            length (beyond parted) `shouldBe` 1
            alone <- says a (revoking laptop)
            shown <- readOn (own alone) parted (book alone) >>= expectRight "続き"
            beyond shown `shouldBe` []
            again <- readBook (own alone) (book alone) >>= expectRight "読み直し"
            shown `shouldBe` again

    it "11.10 捨てる上限は 64MiB（仮。10万件の測定で見直す）" $
        shedAllowance `shouldBe` 64 * 1024 * 1024

    it "FR-EYR-123 失効した端末の記録は、上限を超えた分だけを始末のときに捨て、巻き戻しとは言わない" $
        withDevices [(laptop, Owner)] \made phone' devices -> do
            second <- lastOf "二台目" devices
            here <- says phone' (revoking laptop)
            there <- says second =<< subaccount made 31 "みずほ銀行"
            -- 失効の後の挨拶は、新しい鍵で封をするので、失効した端末には読めない。その前の挨拶に答えた分が、後から届く
            got <- parcelsFor there phone' >>= receives here
            within <- settles got
            droppedIn (book within) `shouldBe` 0
            cut <- settlingWithin 0 (own got) (localStore (place got)) (book got)
            droppedIn cut `shouldBe` 1
            headsOf cut `shouldBe` headsOf (book here)
            again <- openLineage (organization made) (own got) (localStore (place got)) >>= expectRight "開く"
            droppedIn again `shouldBe` 1
            noticesOf again `shouldBe` []

    it "FR-MEM-003 失効した端末には、何も渡さない" $
        withDevices [(laptop, Owner)] \_ phone' devices -> do
            second <- lastOf "二台目" devices
            hello <- greeting (own second) (book second) >>= expectRight "挨拶"
            here <- says phone' (revoking laptop)
            sent <- newIORef (0 :: Int)
            refused <-
                answering (own here) (book here) laptop hello (\_ -> modifyIORef' sent (+ 1))
            either show (const "渡した") refused `shouldBe` "NotShared NotServed"
            readIORef sent `shouldReturn` 0
