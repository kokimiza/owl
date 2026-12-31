-- | 一往復のやり取り、証言、付帯物、空の場所への受け取り（設計書 5 章）。
module ShareSpec (spec) where

import Data.Foldable (for_, toList)
import Data.IORef
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Exchanging
import Eyrie
import Eyrie.Establish (createRecord)
import Eyrie.Format.Commit (largest)
import Eyrie.Format.Message (Parcel (..), readParcel, renderParcel)
import Eyrie.Record (Done (..), heads)
import Eyrie.Store
import Eyrie.Testing.Bank
import Eyrie.Testing.Disk
import Eyrie.Testing.Passbook
import Passbooks
import Sharing

import Eyrie.Sync qualified as Sync


spec :: Spec
spec = describe "端末の間で渡す" do
    describe "一往復のやり取り" do
        it "FR-EYR-044 互いに一度ずつ挨拶すると、同じ答えになる。もう一度挨拶しても、何も届かない" do
            (one, two) <- apart
            (one', two') <- exchanged (one, "founder", theFounder) (two, "deputy", theDeputy)
            a <- fst <$> onDisk one' opening
            b <- fst <$> onDisk two' opening
            answers a `shouldBe` answers b
            Set.size (heads a) `shouldBe` 2
            hello <- greeting theFounder one'
            sent <- replies hello two'
            sum (map (length . commitsOf) sent) `shouldBe` 0
            concatMap attachmentsOf sent `shouldBe` []

        it "FR-EYR-025 挨拶と伝文に、平文の中身は現れない" do
            (_, disk) <- onDisk emptyDisk \store -> founded store >>= note "ひみつのメモ"
            hello <- greeting theFounder disk
            empty' <- greeting theFounder . onlyRoot $ disk
            sent <- replies empty' disk
            length sent `shouldSatisfy` (> 0)
            for_ (hello : sent) \bytes -> do
                bytes `shouldSatisfy` (not . BS.isInfixOf "\xe3\x81\xb2\xe3\x81\xbf\xe3\x81\xa4")
                for_ ["commits", "bank", "deposit", "parents"] \word -> bytes `shouldSatisfy` (not . BS.isInfixOf word)

        it "鍵の封筒が先に届き、開けるようになったら、待っていたものも入る" do
            (_, base) <- onDisk emptyDisk founded
            let
                wrapped = Attachment "sealed-key" "鍵の封筒の中身"
            (_, chief) <- onDisk base \store -> do
                r <- opening store
                _ <- says r (dismissing r) >>= outcome
                attach store [wrapped] >>= (`shouldBe` Right ())
            holding <- newIORef (custodyOf bookName (toList (sampleRecordKey 1)))
            hello <- greeting theFounder base
            sent <- replies hello chief
            _ <- onDisk base \store -> do
                r <-
                    openingWith custodian {findKey = \name -> readIORef holding >>= (`findKey` name)} store >>= outcome
                got <- receiving r theDeputy sent
                Map.size (waiting got) `shouldBe` 1
                Right have <- attachedTo store
                Map.elems (attachedOnes have) `shouldBe` [wrapped]
                writeIORef holding custodian
                after' <- taking got []
                Set.size (added after') `shouldBe` 1
            pure ()

        it "運び手の上限を超えない伝文に分け、すべてを渡す" do
            (_, base) <- onDisk emptyDisk founded
            (_, whole) <- onDisk base \store -> do
                attach store [Attachment "k" (BS.replicate 700 n) | n <- [1 .. 9]] >>= (`shouldBe` Right ())
                opening store >>= deposits 40
            hello <- greeting theFounder base
            for_ [2_000, 3_000, 9_001, wide] \limit -> do
                sent <- fst <$> onDisk whole (\store -> opening store >>= \r -> collectedWithin limit r hello)
                maximum (map BS.length sent) `shouldSatisfy` (<= limit)
                (length (concatMap attachmentsOf sent), length (concatMap commitsOf sent)) `shouldBe` (9, 40)
                -- 詰められるだけ詰める。隣り合う二つの伝文が、一つに収まることはない
                let
                    alike =
                        [ map BS.length (filter (not . null . commitsOf) sent)
                        , map BS.length (filter (not . null . attachmentsOf) sent)
                        ]
                for_ alike \sizes -> zipWith (+) sizes (drop 1 sizes) `shouldSatisfy` all (> limit)

        it "復旧が並行して使われ、決着するまでは、どちらから見ても使ってよい鍵で、要約に封をする" do
            (spare, base) <- onDisk emptyDisk \store -> do
                let
                    withSpare =
                        draftOf
                            ( governing (Enrol (Enrolment (Set.fromList [Write, Manage]) Nothing ItsSignature)) "founder"
                                :| governing successor "spare"
                                : [ governing (Entrust k (Set.singleton (EnrolledHere 0))) ""
                                  | Just k <- [sampleRecordKey 1 >>= nameOfKey bookName]
                                  ]
                            )
                r <- createRecord passbook custodian store bookName 0 (signerFor "founder") withSpare >>= outcome
                pure (Principal (rootOf r) 1)
            let
                recovering n =
                    snd <$> onDisk base \store -> do
                        r <- openingWith every store >>= outcome
                        at <- sole r
                        saysAs "spare" spare r at (replaced r n) >>= outcome
                every = custodyOf bookName (foldMap (toList . sampleRecordKey) [1 .. 5])
                replaced r n =
                    governing (Enrol (Enrolment (Set.fromList [Write]) Nothing ItsSignature)) (BS.pack [fromIntegral n])
                        :| governing successor (BS.pack [100, fromIntegral n])
                        : [ governing (Entrust k (Set.fromList [Enrolled (theFounder r), EnrolledHere 0])) ""
                          | Just k <- [sampleRecordKey n >>= nameOfKey bookName]
                          ]
            for_ [(2, 3), (4, 5)] \(m, n) -> do
                one <- recovering m
                two <- recovering n
                (fromOne, _) <- onDisk one (\store -> openingWith every store >>= outcome >>= everything)
                _ <- onDisk two \store -> do
                    r <- recordNow <$> (openingWith every store >>= outcome >>= (`taking` fromOne))
                    Set.size (heads r) `shouldBe` 2
                    hello <- greet r (theFounder r) >>= either (fail . show) (pure . toSend)
                    sealedBy hello `shouldBe` (sampleRecordKey 1 >>= nameOfKey bookName)
                pure ()

        it "最大のコミットが一つも入らない上限は、作れない" do
            let
                fits = BS.length (renderParcel (Parcel [] [] [BS.replicate largest 0]))
            limitBytes smallestLimit `shouldBe` fits
            mkParcelLimit fits `shouldBe` Just smallestLimit
            limitBytes <$> mkParcelLimit (fits + 1) `shouldBe` Just (fits + 1)
            for_ [fits - 1, 0, -1, minBound] \n -> mkParcelLimit n `shouldBe` Nothing
            -- 運び手の上限までに、包む分の余裕がある
            fits `shouldSatisfy` (< 16 * 1024 * 1024)

        it "登録していない主体では、挨拶を作らない" do
            _ <- onDisk emptyDisk \store -> do
                r <- founded store
                greet r (Principal (rootOf r) 99) >>= (`shouldBe` Left NotOneOfUs)
            pure ()

        it "FR-MEM-003 接続したまま失効させた相手には、コミットも、付帯物も、証言も渡さない" do
            (_, base) <- onDisk emptyDisk founded
            (_, chief) <- onDisk base \store -> do
                attach store [Attachment "k" "v"] >>= (`shouldBe` Right ())
                opening store >>= deposits 2 >>= attesting
            hello <- greeting theDeputy base
            _ <- onDisk chief \store -> do
                r <- opening store
                collectedFor theDeputy wide r hello >>= (`shouldSatisfy` ((> 2) . length))
                r' <- says r (dismissing r) >>= outcome
                respond r' (theFounder r') (theDeputy r') smallestLimit hello (const (expectationFailure "何も送らない"))
                    >>= (`shouldBe` Left NotServed) . fmap warnings
                -- 同じ挨拶でも、別の端末の接続なら渡す
                collectedFor theFounder wide r' hello >>= (`shouldSatisfy` ((> 2) . length))
            pure ()

        it "相手が鍵を替えた後でも、相手がまだ知らない自分の登録を渡せて、その後は互いに渡せる" do
            (_, base) <- onDisk emptyDisk founded
            let
                firstKey = custodyOf bookName (toList (sampleRecordKey 1))
                device = Enrol (Enrolment (Set.fromList [Write]) Nothing ItsSignature)
            (_, chief) <- onDisk base \store -> opening store >>= \r -> says r (dismissing r) >>= outcome
            (laptop, newer) <- onDisk base \store -> do
                r <- opening store
                let
                    handing =
                        [ governing (Entrust k (Set.singleton (EnrolledHere 0))) ""
                        | Just k <- [sampleRecordKey 1 >>= nameOfKey bookName]
                        ]
                r' <- says r (governing device "laptop" :| handing) >>= outcome
                (`Principal` 0) <$> sole r'
            hello <- greeting theFounder chief
            introduction <-
                fst <$> onDisk newer \store -> do
                    r <- openingWith firstKey store >>= outcome
                    collectedBy (const laptop) theFounder wide r hello
            helloBack <- greeting (const laptop) newer
            _ <- onDisk chief \store -> do
                r <- opening store
                respond r (theFounder r) laptop smallestLimit helloBack (const (expectationFailure "まだ渡さない"))
                    >>= (`shouldBe` Left NotOneOfUs) . fmap warnings
                r' <- receiving r theFounder introduction
                serves r' laptop `shouldBe` True
                sum . map (length . commitsOf) <$> collectedFor (const laptop) wide r' helloBack >>= (`shouldBe` 1)
            -- 相手が自分の登録を知っていれば、要約を読めない間は、コミットを渡さない
            silent <-
                fst <$> onDisk newer \store -> do
                    r <- openingWith firstKey store >>= outcome
                    collectedBy theDeputy theFounder wide r hello
            concatMap commitsOf silent `shouldBe` []

        it "登録を知らない相手には、何も渡さない" do
            (_, base) <- onDisk emptyDisk founded
            hello <- greeting theFounder base
            _ <- onDisk base \store -> do
                r <- opening store
                respond
                    r
                    (theFounder r)
                    (Principal (rootOf r) 99)
                    smallestLimit
                    hello
                    (const (expectationFailure "何も送らない"))
                    >>= (`shouldBe` Left NotOneOfUs) . fmap warnings
            pure ()

        it "封をする鍵がなければ、コミットを受け取れないことを知らせる" do
            (_, base) <- onDisk emptyDisk founded
            holding <- newIORef custodian
            _ <- onDisk base \store -> do
                r <-
                    openingWith custodian {findKey = \name -> readIORef holding >>= (`findKey` name)} store >>= outcome
                fmap asking <$> greet r (theFounder r) >>= (`shouldBe` Right ForCommits)
                writeIORef holding custodian {findKey = const (pure (Right Nothing))}
                fmap asking <$> greet r (theFounder r) >>= (`shouldBe` Right ForAttachmentsOnly)
            pure ()

        it "相手の要約を読む鍵がなければ、付帯物だけを渡す" do
            (_, base) <- onDisk emptyDisk \store -> do
                r <- founded store >>= deposits 1
                r <$ attach store [Attachment "k" "v"]
            (_, chief) <- onDisk base \store -> opening store >>= \r -> says r (dismissing r) >>= outcome
            hello <- greeting theFounder (withoutAttached chief)
            sent <-
                fst <$> onDisk base \store -> do
                    r <- openingWith (custodyOf bookName (toList (sampleRecordKey 1))) store >>= outcome
                    collected r hello
            map attachmentsOf sent `shouldBe` [[Attachment "k" "v"]]
            concatMap commitsOf sent `shouldBe` []

        it "途中で切れた伝文、余りのある伝文、印の違う伝文は、何も置かずに断る" do
            (one, two) <- apart
            hello <- greeting theFounder one
            sent <- replies hello two
            (_, later) <- onDisk one \store -> do
                r <- opening store
                for_ sent \parcel ->
                    for_
                        [BS.dropEnd 1 parcel, BS.take 13 parcel, BS.take 5 parcel, "", parcel <> "x", "x" <> parcel, hello]
                        \bad ->
                            receiveParcel r (theFounder r) (const True) bad >>= \case
                                Left (NotUnderstandable _) -> pure ()
                                unexpected -> expectationFailure (show (fmap (const ()) unexpected))
                respond r (theDeputy r) (theFounder r) smallestLimit "junk" (const (expectationFailure "何も送らない")) >>= \case
                    Left (NotUnderstandable _) -> pure ()
                    unexpected -> expectationFailure (show (fmap warnings unexpected))
            filesOf later `shouldBe` filesOf one

    describe "付帯物" do
        it "FR-EYR-125 同じものは一つになり、壊れたら知らせ、もう一度受け取れば直る" do
            (_, disk) <- onDisk emptyDisk \store -> do
                _ <- founded store
                attach store [Attachment "a" "x", Attachment "a" "x", Attachment "b" "x"] >>= (`shouldBe` Right ())
            let
                paths = filesIn Attached disk
            length paths `shouldBe` 2
            for_ (take 1 paths) \path -> do
                _ <- onDisk (damageFile path spoil disk) \store -> do
                    Right broken <- attachedTo store
                    (Map.size (attachedOnes broken), Set.size (spoiledOnes broken)) `shouldBe` (1, 1)
                    attach store [Attachment "a" "x", Attachment "b" "x"] >>= (`shouldBe` Right ())
                    Right mended <- attachedTo store
                    (Map.size (attachedOnes mended), Set.size (spoiledOnes mended)) `shouldBe` (2, 0)
                pure ()

        it "利用側が認めない付帯物は、置かない" do
            (_, base) <- onDisk emptyDisk founded
            (_, other) <- onDisk base \store -> attach store [Attachment "junk" "x"]
            hello <- greeting theFounder base
            sent <- replies hello other
            (_, later) <- onDisk base \store -> do
                r <- opening store
                for_ sent \parcel -> do
                    got <- receiveParcel r (theFounder r) (const False) parcel >>= either (fail . show) pure
                    unchanged <- Sync.afterDelivery got Sync.NoKeysAdded
                    completed unchanged \ws delivery -> do
                        ws `shouldBe` warnings got
                        case delivery of
                            Sync.ReceivedOnly received -> unwelcome received `shouldBe` 1
                            _ -> expectationFailure "鍵が増えていないのに再検査した"
                    checked <- Sync.afterDelivery got Sync.KeysAdded
                    completed checked \_ delivery -> case delivery of
                        Sync.Rechecked received again -> do
                            unwelcome received `shouldBe` 1
                            added again `shouldBe` Set.empty
                        _ -> expectationFailure "鍵の取込み後に再検査できなかった"
            filesIn Attached later `shouldBe` []

    describe "証言" do
        it "FR-EYR-126 番号は一つずつ増え、進んでいなければ前のものを返す" do
            _ <- onDisk emptyDisk \store -> do
                r <- founded store
                one <- attesting r
                again <- attesting r
                again `shouldBe` one
                r' <- deposits 1 r
                two <- attesting r'
                two `shouldNotBe` one
                compareWith r' (theFounder r) (Just two) `shouldReturn` Right SameAsControl
                compareWith r' (theFounder r) (Just one) `shouldReturn` Right PastControl
            pure ()

        it "自分の鍵で署名していない証言は、作れない" do
            _ <- onDisk emptyDisk \store -> do
                r <- founded store
                attest r (theFounder r) (signerFor "deputy") [] >>= (`shouldBe` Left NotEnrolled)
            pure ()

        it "FR-EYR-036 控えがない、読めない、ほかの端末のものなら、一致したとは言わない" do
            _ <- onDisk emptyDisk \store -> do
                r <- founded store
                other <- attest r (theDeputy r) (signerFor "deputy") [] >>= either (fail . show) pure
                for_ [Nothing, Just "junk", Just (spoil other), Just other] \control ->
                    compareWith r (theFounder r) control `shouldReturn` Right Unconfirmed
            pure ()

        it "FR-EYR-036 古い写しに戻した記録は、控えより前だと分かり、証言を断る" do
            (_, old) <- onDisk emptyDisk founded
            (control, _) <- onDisk old \store -> opening store >>= deposits 2 >>= attesting
            _ <- onDisk old \store -> do
                r <- opening store
                compareWith r (theFounder r) (Just control) `shouldReturn` Right BeforeControl
                attest r (theFounder r) (signerFor "founder") [control] >>= (`shouldBe` Left (Behind 1))
            pure ()

        it "FR-EYR-127 控えも消えた古い写しでも、ほかの端末から自分の証言が戻ると、巻き戻しに気付く" do
            (_, old) <- onDisk emptyDisk founded
            (_, one) <- onDisk old \store -> opening store >>= deposits 2 >>= attesting
            (_, two) <- exchanged (one, "founder", theFounder) (old, "deputy", theDeputy)
            hello <- greeting theFounder old
            apart' <- replies hello two
            let
                -- 証言と、足りなかったコミットが、一つの伝文で届いても気付く
                sent = [renderParcel (foldr (joined . readParcel) (Parcel [] [] []) apart')]
                joined (Right (Parcel a b c)) (Parcel a' b' c') = Parcel (a <> a') (b <> b') (c <> c')
                joined (Left _) rest = rest
            _ <- onDisk old \store -> do
                r <- opening store
                found' <- newIORef []
                r' <- receivingWith (\got -> modifyIORef' found' (<> findings got)) r theFounder sent
                readIORef found' >>= (`shouldBe` [RolledBack 1])
                -- 受け取り直した後は、続きの番号で証言できる
                receivingWith (\got -> findings got `shouldBe` []) r' theFounder sent >>= \_ -> pure ()
                deposits 1 r' >>= attesting >>= \next -> compareWith r' (theFounder r) (Just next) >>= (`shouldBe` Right BeforeControl)
            pure ()

        it "FR-EYR-127 同じ番号の違う証言は、両方を残して知らせる" do
            (_, base) <- onDisk emptyDisk founded
            let
                branch n = do
                    (_, disk) <- onDisk base \store -> do
                        r <- opening store
                        says r (banking (Deposit 0 0 n) :| []) >>= outcome >>= attesting
                    pure disk
            one <- branch 1
            two <- branch 2
            hello <- greeting theFounder one
            sent <- replies hello two
            (_, later) <- onDisk one \store -> do
                r <- opening store
                found' <- newIORef []
                r' <- receivingWith (\got -> modifyIORef' found' (<> findings got)) r theDeputy sent
                readIORef found' >>= (`shouldBe` [Contradicts (theFounder r) 1])
                -- もう一度届いても、増えない
                writeIORef found' []
                _ <- receivingWith (\got -> modifyIORef' found' (<> findings got)) r' theDeputy sent
                readIORef found' >>= (`shouldBe` [])
                pure ()
            length (filesIn Witnesses later) `shouldBe` 3

        it "FR-EYR-127 矛盾をいくつ送られても、証拠は著者ごとに一組だけ残す" do
            (_, base) <- onDisk emptyDisk founded
            let
                branch n =
                    fst <$> onDisk base \store -> do
                        r <- opening store >>= \r -> says r (banking (Deposit 0 0 n) :| []) >>= outcome
                        one <- attesting r
                        two <- deposits 1 r >>= attesting
                        pure [one, two]
            ones <- branch 1
            twos <- branch 2
            (_, later) <- onDisk base \store -> do
                r <- opening store
                hear r (Just (theDeputy r)) (heads r) (ones <> twos)
                    >>= (`shouldBe` Right [Contradicts (theFounder r) 1, Contradicts (theFounder r) 2])
                hear r (Just (theDeputy r)) (heads r) (ones <> twos)
                    >>= (`shouldBe` Right [Contradicts (theFounder r) 2])
            length (filesIn Witnesses later) `shouldBe` 3
            (_, more) <- onDisk base \store -> do
                r <- opening store
                hear r (Just (theDeputy r)) (heads r) (take 1 ones <> take 1 twos <> drop 1 ones <> drop 1 twos)
                    >>= (`shouldBe` Right [Contradicts (theFounder r) 1, Contradicts (theFounder r) 2])
            length (filesIn Witnesses more) `shouldBe` 3

        it "FR-EYR-127 前より古い証言は、受け入れない" do
            (oldOne, disk) <- onDisk emptyDisk \store -> do
                r <- founded store
                old <- attesting r
                deposits 1 r >>= attesting >>= \_ -> pure old
            _ <- onDisk disk \store -> do
                r <- opening store
                hear r (Just (theDeputy r)) (heads r) [oldOne] >>= (`shouldBe` Right [Outdated (theFounder r) 1])
            pure ()
    where
        successor = EnrolForOneUse (Set.fromList [Write, Manage])
        attesting r = attest r (theFounder r) (signerFor "founder") [] >>= either (fail . show) pure
        withoutAttached disk = foldr dropFile disk (filesIn Attached disk)
        apart = do
            (_, base) <- onDisk emptyDisk founded
            (_, one) <- onDisk base \store -> opening store >>= deposits 3
            (_, two) <- onDisk base \store -> do
                attach store [Attachment "k" "v"] >>= (`shouldBe` Right ())
                r <- opening store
                saysAs "deputy" (theDeputy r) r (rootOf r) (banking (Deposit 0 0 7) :| []) >>= outcome
            pure (one, two)

        greeting who disk =
            fst
                <$> onDisk
                    disk
                    (\store -> opening store >>= \r -> greet r (who r) >>= either (fail . show) (pure . toSend))
        replies hello disk = fst <$> onDisk disk (\store -> opening store >>= (`collected` hello))
