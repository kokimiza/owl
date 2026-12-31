{- | 仮想の時計の上で、何台もの端末をやり取りさせる（設計書 9.5）。

通信だけが作り物で、記録・挨拶・取り込み・統合は、公開している操作をそのまま使う。同じ種なら、同じ経過になる。
-}
module Eyrie.Testing.Fleet
    ( Conditions (..)
    , Policy (..)
    , Outcome (..)
    , Millis
    , calm
    , sail
    )
where

import Control.Monad (unless, when)
import Data.Bits (shiftR, xor)
import Data.ByteString (ByteString)
import Data.Foldable (for_, toList)
import Data.IORef
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Word (Word64)

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie hiding (problems)
import Eyrie.Establish (adoptRecord, createRecord)
import Eyrie.History (idOf, lineageAt, size)
import Eyrie.Judge (history)
import Eyrie.Record (Done (..), heads)
import Eyrie.Testing.Bank
import Eyrie.Testing.Memory
import Eyrie.Testing.Passbook


type Millis = Int


data Conditions = Conditions {
    devices :: Int
    , notes :: Int
    -- ^ 記録する件数
    , within :: Millis
    -- ^ この間に、無作為な時刻と端末で記録する
    , latency :: (Millis, Millis)
    , slowly :: Int
    -- ^ 百回に何回、伝文が 10 倍遅れるか
    , outages :: Int
    -- ^ 切断の回数。その間の伝文は届かない
    , outageLasts :: (Millis, Millis)
    , dismissal :: Bool
    -- ^ 途中で一台を失効させる。失効した端末は、書き続け、送り続ける
    , recovery :: Bool
    -- ^ 途中で一台を、復旧用の主体で登録し直す
    , policy :: Policy
    }
    deriving stock (Eq, Show)


-- | いつ統合するか。どれも、利用者が記録しようとしたときに先端が分かれていれば、先に統合する。
data Policy
    = -- | 分かれたと知ったら、すぐに
      Promptly
    | -- | 記録しようとしたときだけ
      WhenWriting
    | -- | 何も変わらない時間が続いたら。長さは、全員に共通の分と、端末の順番ごとに足す分
      Settling Millis Millis
    deriving stock (Eq, Show)


-- | 近くのネットワークで、切断も失効もない。
calm :: Conditions
calm = Conditions 10 30 10_000 (5, 200) 5 0 (0, 0) False False (Settling 2_000 500)


data Outcome = Outcome {
    written :: Int
    , merges :: Int
    , agreed :: Bool
    -- ^ 使える端末のすべてで、先端・採否・状態が同じ
    , excluded :: Int
    -- ^ 採用されなかった記録の数
    , tipsLeft :: Int
    , quietAfter :: Millis
    -- ^ 最後の記録から、どの端末も変わらなくなるまで
    , exchanged :: Int
    -- ^ 運んだまとまりの数
    , problems :: [String]
    }
    deriving stock (Eq, Show)


type Book = Record () Permission Act Balances Problem


data Device = Device {
    shelf :: Store
    , book :: IORef Book
    , me :: IORef (Principal, ByteString)
    , keysHeld :: IORef (Set Int)
    , online :: IORef Bool
    , version :: IORef Int
    , announcing :: IORef Bool
    }


data Happening
    = Writes Int
    | Announces Int
    | Hears Int Int
    | -- | 挨拶が届く
      Hello Int Int ByteString
    | Delivery Int ByteString
    | Goes Int Bool
    | -- | この版のまま変わっていなければ、統合する
      Joins Int Int
    | Dismisses
    | Recovers
    | -- | 知らせが失われても追い付くよう、ときどき全員に挨拶する
      Rounds Int


sail :: Conditions -> Int -> IO Outcome
sail c seed = do
    dice <- newIORef (fromIntegral seed * 0x9E3779B97F4A7C15 + 1 :: Word64)
    clock <- newIORef 0
    agenda <- newIORef Map.empty
    issue <- newIORef (0 :: Int)
    lastWrite <- newIORef 0
    lastChange <- newIORef 0
    count <- newIORef (0 :: Int)
    parcels <- newIORef (0 :: Int)
    -- 統合が増え続けたら打ち切る
    joined <- newIORef (0 :: Int)
    troubled <- newIORef []
    refusal <- newIORef ""
    outsiders <- newIORef Set.empty
    fleet <- launch (devices c)
    let
        everyone = [0 .. devices c - 1]
        device = (fleet Map.!)
        roll (low, high) = do
            modifyIORef' dice next
            n <- readIORef dice
            pure (low + fromIntegral (n `mod` fromIntegral (max 1 (high - low + 1))))
        at when' what = do
            n <- readIORef issue
            writeIORef issue (n + 1)
            modifyIORef' agenda (Map.insert (when', n) what)
        after delay what = readIORef clock >>= \now -> at (now + delay) what
        transmits from what = do
            up <- readIORef (online (device from))
            when up do
                slow <- roll (1, 100)
                delay <- roll (latency c)
                after (if slow <= slowly c then 10 * delay else delay) what
        note d problem = modifyIORef' troubled ((show d <> ": " <> problem) :)

        -- 記録が変わったか、鍵が増えた
        changes d r = do
            writeIORef (book (device d)) r
            modifyIORef' (version (device d)) (+ 1)
            gone <- readIORef outsiders
            unless (Set.member d gone) (readIORef clock >>= writeIORef lastChange)
            waiting' <- readIORef (announcing (device d))
            unless waiting' do
                writeIORef (announcing (device d)) True
                after 50 (Announces d)
            v <- readIORef (version (device d))
            case policy c of
                Promptly -> after 0 (Joins d v)
                WhenWriting -> pure ()
                Settling quiet turn -> after (quiet + turn * d) (Joins d v)

        joining d = do
            r <- readIORef (book (device d))
            (who, _) <- readIORef (me (device d))
            storm <- readIORef joined
            when (storm >= 10 * notes c) (writeIORef agenda Map.empty)
            when (Set.size (heads r) > 1) do
                mergeHeads r who >>= \case
                    Right (Done r' _) -> modifyIORef' joined (+ 1) *> changes d r'
                    Left failure | expectable failure -> pure ()
                    Left failure -> note d ("merge " <> show failure)

        -- 先端が一つにならなければ（競合）、一つの分岐に足す
        saying d acts = do
            joining d
            r <- readIORef (book (device d))
            (who, secretKey) <- readIORef (me (device d))
            case Set.toList (position r) of
                [] -> pure Nothing
                parent : _ ->
                    append r parent who (signerFor secretKey) (draftOf (acts r who)) >>= \case
                        Right (Done r' _) -> do
                            changes d r'
                            readIORef clock >>= writeIORef lastWrite
                            pure
                                ( foldr
                                    (const . Just)
                                    Nothing
                                    (Map.keys (Map.difference (judgements (calculated r')) (judgements (calculated r))))
                                )
                        Left failure -> do
                            writeIORef refusal (show failure)
                            unless (expectable failure) (note d ("append " <> show failure))
                            pure Nothing

        retries d what = do
            now <- readIORef clock
            why <- readIORef refusal
            if now < horizon + 60_000 then after 500 what else note d ("gave up: " <> why)

        greets d to = do
            r <- readIORef (book (device d))
            (who, _) <- readIORef (me (device d))
            greet r who >>= either (note d . ("greet " <>) . show) (transmits d . Hello to d . toSend)

        -- 鍵の封筒の代わりに、鍵の番号と、だれに渡さないかだけを運ぶ
        letterFor :: Int -> Int -> Attachment
        letterFor n leaving = Attachment "key" (BS.pack [fromIntegral n, fromIntegral leaving])
        learns d = do
            had <- readIORef (keysHeld (device d))
            attachedTo (shelf (device d)) >>= \case
                Left failure -> note d (show failure)
                Right there -> do
                    let
                        given =
                            Set.fromList
                                [ fromIntegral n
                                | Attachment "key" bytes <- toList (attachedOnes there)
                                , [n, leaving] <- [BS.unpack bytes]
                                , fromIntegral leaving /= d
                                ]
                    writeIORef (keysHeld (device d)) (Set.union had given)
                    pure ()

        others leaving =
            Set.fromList . map Enrolled . filter (`notElem` leaving)
                <$> traverse (fmap fst . readIORef . me . device) everyone

        happens = \case
            Writes d -> do
                n <- roll (1, 1_000)
                saying d (\_ _ -> banking (Deposit 0 0 n) :| []) >>= \case
                    Just _ -> modifyIORef' count (+ 1)
                    Nothing -> do
                        gone <- readIORef outsiders
                        -- 新しい鍵がまだ届いていないときは、少し待ってやり直す
                        unless (Set.member d gone) (retries d (Writes d))
            Announces d -> do
                writeIORef (announcing (device d)) False
                for_ (filter (/= d) everyone) \to -> transmits d (Hears to d)
            Hears d from -> whenUp d (greets d from)
            Hello d from bytes -> whenUp d do
                r <- readIORef (book (device d))
                (peer, _) <- readIORef (me (device from))
                gone <- readIORef outsiders
                (who, _) <- readIORef (me (device d))
                respond r who peer smallestLimit bytes (\parcel -> transmits d (Delivery from parcel)) >>= \case
                    Left NotServed | Set.member from gone -> pure ()
                    -- 登録がまだ届いていない。届けば、次の挨拶に応える
                    Left NotOneOfUs -> pure ()
                    answer -> either (note d . ("respond " <>) . show) (\done -> for_ (warnings done) (note d . show)) answer
            Delivery d bytes -> whenUp d do
                modifyIORef' parcels (+ 1)
                r <- readIORef (book (device d))
                (who, _) <- readIORef (me (device d))
                receiveParcel r who (const True) bytes >>= \case
                    Left failure -> note d ("receive " <> show failure)
                    Right (Done got _) -> do
                        learns d
                        let
                            r' = recordNow (imported got)
                        if Set.null (added (imported got))
                            then writeIORef (book (device d)) r'
                            else changes d r'
            Goes d up -> do
                writeIORef (online (device d)) up
                when up (for_ (filter (/= d) everyone) (greets d))
            Joins d v -> do
                now <- readIORef (version (device d))
                when (now == v) (joining d)
            Dismisses -> do
                let
                    leaving = devices c - 1
                (gone, _) <- readIORef (me (device leaving))
                staying <- others [gone]
                modifyIORef' (keysHeld (device 0)) (Set.insert 2)
                done <- saying 0 \_ _ ->
                    governing (Revoke gone) "" :| [handing 2 staying]
                case done of
                    Nothing -> retries 0 Dismisses
                    Just _ -> do
                        modifyIORef' outsiders (Set.insert leaving)
                        spreads 0 (letterFor 2 leaving)
            Recovers -> do
                let
                    d = 1
                    dev = device d
                old@(lost, _) <- readIORef (me dev)
                r0 <- readIORef (book dev)
                revoked <- readIORef outsiders
                excludedOnes <- traverse (fmap fst . readIORef . me . device) (Set.toList revoked)
                staying <- others (lost : excludedOnes)
                modifyIORef' (keysHeld dev) (Set.insert 3)
                writeIORef (me dev) (Principal (rootOf r0) (devices c), "spare")
                done <- saying d \_ _ ->
                    governing (Enrol (Enrolment (Set.fromList [Write, Manage]) Nothing ItsSignature)) "renewed"
                        :| [ governing (EnrolForOneUse (Set.fromList [Write, Manage])) "next spare"
                           , governing (Revoke lost) ""
                           , handing 3 (Set.insert (EnrolledHere 0) staying)
                           ]
                case done of
                    Nothing -> writeIORef (me dev) old *> retries d Recovers
                    Just commit -> do
                        writeIORef (me dev) (Principal commit 0, "renewed")
                        spreads d (letterFor 3 (devices c - 1))
            Rounds d -> whenUp d (for_ (filter (/= d) everyone) (greets d))
        spreads d letter = do
            attach (shelf (device d)) [letter] >>= either (note d . show) pure
            learns d
        whenUp d act = readIORef (online (device d)) >>= (`when` act)
        expectable = \case
            NoSafeKey -> True
            KeysMissing _ -> True
            NotAdopted _ -> True
            NothingToJoin -> True
            _ -> False
        run = do
            queue <- readIORef agenda
            for_ (Map.minViewWithKey queue) \(((now, _), what), rest) -> do
                writeIORef agenda rest
                writeIORef clock now
                happens what
                run
        -- 切断が終わってから、挨拶を何度か回す
        horizon = within c + snd (outageLasts c)
    for_ [1 .. notes c] \_ -> do
        d <- roll (0, devices c - 1)
        t <- roll (0, within c)
        at t (Writes d)
    for_ [1 .. outages c] \_ -> do
        d <- roll (0, devices c - 1)
        t <- roll (0, within c)
        lasts <- roll (outageLasts c)
        at t (Goes d False)
        at (t + lasts) (Goes d True)
    when (dismissal c) (at (within c `div` 3) Dismisses)
    when (recovery c) (at (within c `div` 2) Recovers)
    for_ everyone \d -> do
        at horizon (Goes d True)
        for_ [1 .. 12] \k -> at (horizon + 10_000 * k + 100 * d) (Rounds d)
    run
    gone <- readIORef outsiders
    books <- traverse (readIORef . book . device) (filter (`Set.notMember` gone) everyone)
    let
        answers r = (heads r, judgements (calculated r), reading (calculated r))
        ones = Set.unions (map mergesIn books)
    Outcome
        <$> readIORef count
        <*> pure (Set.size ones)
        <*> pure (and (zipWith (\a b -> answers a == answers b) books (drop 1 books)))
        <*> pure (maximum (0 : map (Map.size . Map.filter (not . isAdopted) . judgements . calculated) books))
        <*> pure (maximum (0 : map (Set.size . heads) books))
        <*> ((-) <$> readIORef lastChange <*> readIORef lastWrite)
        <*> readIORef parcels
        <*> readIORef troubled


mergesIn :: Book -> Set CommitId
mergesIn r =
    Set.fromList [i | n <- [0 .. size h - 1], Just (Merge _) <- [lineageAt h n], Just i <- [idOf h n]]
    where
        h = history (calculated r)


handing :: Int -> Set Enrollee -> Typed Plain
handing n to =
    governing
        (Entrust (maybe (errorWithoutStackTrace "鍵の名前") id (sampleRecordKey n >>= nameOfKey theBook)) to)
        ""


-- | 全員が同じ根を持つところから始める。最後に、一度だけ使える主体を登録しておく。
launch :: Int -> IO (Map Int Device)
launch n = do
    first' <- vessel
    let
        rights = Set.fromList [Write, Manage]
        crew = [governing (Enrol (Enrolment rights Nothing ItsSignature)) (named' d) | d <- [0 .. n - 1]]
        opening' = draftOf case crew of
            [] -> banking (Deposit 0 0 0) :| []
            one : more ->
                one
                    :| more
                    <> [ governing (EnrolForOneUse rights) "spare"
                       , handing 1 (Set.fromList (map EnrolledHere [0 .. n]))
                       ]
    root <-
        createRecord
            passbook
            (custodyFor (snd first'))
            (fst first')
            theBook
            0
            (signerFor (named' 0))
            opening'
            >>= either (fail . show) (pure . result)
    envelopes <-
        envelopesFor root maxBound (lackedBy root Set.empty) >>= either (fail . show) (pure . carried)
    rest <-
        traverse
            ( \d -> do
                (at, keys) <- vessel
                r <-
                    adoptRecord passbook (custodyFor keys) at theBook (rootOf root) envelopes
                        >>= either (fail . show) (pure . recordNow . result)
                (d,) <$> manned d at keys r
            )
            [1 .. n - 1]
    one <- uncurry (manned 0) first' root
    pure (Map.fromList ((0, one) : rest))
    where
        vessel = (,) <$> memoryStore <*> newIORef (Set.singleton 1)
        named' :: Int -> ByteString
        named' d = "device-" <> BS.pack [fromIntegral d]
        manned d at keys r =
            Device at
                <$> newIORef r
                <*> newIORef (Principal (rootOf r) d, named' d)
                <*> pure keys
                <*> newIORef True
                <*> newIORef 0
                <*> newIORef False
        custodyFor keys =
            (custodyOf theBook []) {
                findKey = \name -> do
                    held <- readIORef keys
                    findKey (custodyOf theBook (foldMap (toList . sampleRecordKey) (Set.toList held))) name
                }


theBook :: RecordName
theBook = maybe (errorWithoutStackTrace "記録の名前") id (recordName (BS.replicate 16 7))


next :: Word64 -> Word64
next s0 = s2 `xor` (s2 * 0x2545F4914F6CDD1D `shiftR` 31)
    where
        s1 = s0 + 0x9E3779B97F4A7C15
        s2 = (s1 `xor` (s1 `shiftR` 30)) * 0xBF58476D1CE4E5B9
