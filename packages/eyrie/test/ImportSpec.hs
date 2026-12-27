-- | 届いたコミットの取り込み（設計書 5.3、FR-EYR-045）。
module ImportSpec (spec) where

import Data.Foldable (for_, toList)
import Data.IORef
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie
import Eyrie.Format.Body
import Eyrie.Format.Commit hiding (Commit)
import Eyrie.Open (openRecord)
import Eyrie.Record (heads)
import Eyrie.Store (Store (..))
import Eyrie.Testing.Bank
import Eyrie.Testing.Disk
import Eyrie.Testing.Passbook
import FormatSamples (nonceOf)
import Passbooks
import Placing
import Sharing


spec :: Spec
spec = describe "取り込み" do
    it "FR-EYR-045 足りないものを受け取ると、同じ答えになる。二度目は何も変わらない" do
        (_, base) <- onDisk emptyDisk founded
        (_, oneDisk) <- onDisk base \store -> opening store >>= deposits 3
        ((), _) <- onDisk base \store -> do
            two <- opening store >>= deposits 2
            sent <- sentTo two oneDisk
            got <- taking two sent
            Set.size (added got) `shouldBe` 3
            Set.size (heads (recordNow got)) `shouldBe` 2
            again <- taking (recordNow got) sent
            added again `shouldBe` Set.empty
            answers (recordNow again) `shouldBe` answers (recordNow got)
            reopened <- opening store
            answers reopened `shouldBe` answers (recordNow got)
            troubles reopened `shouldBe` []
        pure ()

    it "FR-EYR-045 親が届くまで待たせ、届いたら、まとめて入れる" do
        (envelopes, base) <- chain 3
        ((), _) <- onDisk base \store -> do
            r <- opening store
            early <- taking r (drop 1 envelopes)
            added early `shouldBe` Set.empty
            answers (recordNow early) `shouldBe` answers r
            Map.size (waiting (recordNow early)) `shouldBe` 2
            -- 開き直しても、待たせたまま
            later <- opening store
            Map.size (waiting later) `shouldBe` 2
            got <- taking later (take 1 envelopes)
            Set.size (added got) `shouldBe` 3
            waiting (recordNow got) `shouldSatisfy` Map.null
            waiting <$> opening store >>= (`shouldSatisfy` Map.null)
        pure ()

    it "FR-EYR-026 鍵がないものは待たせ、鍵が手に入ったら入れる" do
        (_, base) <- onDisk emptyDisk founded
        (one, oneDisk) <- onDisk base \store -> do
            r <- opening store
            says r (dismissing r) >>= outcome >>= deposits 1
        ((), _) <- onDisk base \store -> do
            two <- openingWith lesser store >>= outcome
            sent <- sentTo two oneDisk
            got <- taking two sent
            -- 失効のコミットそのものも、新しい鍵で封がしてある
            length [() | Key _ <- need <$> Map.elems (waiting (recordNow got))] `shouldBe` 2
            later <- opening store >>= (`taking` [])
            answers (recordNow later) `shouldBe` answers one
        pure ()

    it "FR-EYR-045 壊れたものと偽りのものは、履歴の外に置き、ほかは取り込む" do
        (envelopes, base) <- chain 2
        r <- fst <$> onDisk base opening
        (forgedId, forged) <-
            sealing "deputy" (numbered 71 (following base (rootOf r) (rootOf r) 0 (banking (Deposit 0 0 9))))
        ((), later) <- onDisk base \store -> do
            two <- opening store
            got <- taking two (forged : foldMap (pure . spoil) (take 1 envelopes) <> ["junk"] <> envelopes)
            Set.size (added got) `shouldBe` 2
            turnedAway got
                `shouldMatchList` [Untrue forgedId BadSignature, Spoiled NotAuthentic, Spoiled (Broken NotAnEnvelope)]
            troubles (recordNow got) `shouldBe` []
        length (filesIn "book/refused/" later) `shouldBe` 3

    it "FR-EYR-102 失効した端末の、前後の見分けがつかない記録も、履歴に入れて除外する" do
        (_, base) <- onDisk emptyDisk founded
        (_, thiefDisk) <- onDisk base \store -> do
            r <- opening store
            saysAs "deputy" (theDeputy r) r (rootOf r) (banking (Deposit 0 0 50) :| []) >>= outcome
        ((), _) <- onDisk base \store -> do
            r <- opening store
            two <- says r (dismissing r) >>= outcome
            sent <- sentTo two thiefDisk
            got <- taking two sent
            Set.size (added got) `shouldBe` 1
            turnedAway got `shouldBe` []
            [() | BeyondBoundary _ <- Map.elems (judgements (calculated (recordNow got)))] `shouldBe` [()]
            (heads (recordNow got), reading (calculated (recordNow got)))
                `shouldBe` (heads two, reading (calculated two))
        pure ()

    it "FR-EYR-055 失効が後から届くと、前からあったものの採否が変わったと知らせる" do
        (_, base) <- onDisk emptyDisk founded
        (_, chiefDisk) <- onDisk base \store -> opening store >>= \r -> says r (dismissing r) >>= outcome
        ((), _) <- onDisk base \store -> do
            r <- opening store
            mine <- saysAs "deputy" (theDeputy r) r (rootOf r) (banking (Deposit 0 0 50) :| []) >>= outcome
            sent <- sentTo mine chiefDisk
            got <- taking mine sent
            Map.keysSet (changed got) `shouldBe` heads mine
            [() | BeyondBoundary _ <- became <$> toList (changed got)] `shouldBe` [()]
        pure ()

    it "FR-EYR-119 統合は作らない" do
        (envelopes, base) <- chain 1
        ((), later) <- onDisk base \store -> do
            r <- opening store >>= deposits 1
            got <- taking r envelopes
            Set.size (heads (recordNow got)) `shouldBe` 2
        [() | c <- stored later, MergeBody _ <- [bodyContent (bodyOf c)]] `shouldBe` []

    it "EI-7 抹消の宣言がある値は、届いても置かない" do
        ((sentBefore, ref), oneDisk) <- onDisk emptyDisk \store -> do
            (r, ref) <- founded store >>= note "消すもの"
            bytes <- envelopesFor r maxBound (lackedBy r Set.empty) >>= either (fail . show) (pure . carried)
            _ <- says r (erasing ref :| []) >>= outcome
            pure (bytes, ref)
        withValues oneDisk `shouldBe` []
        let
            base = onlyRoot oneDisk
        ((), later) <- onDisk base \store -> do
            two <- opening store
            declaration <- drop 1 <$> sentTo two oneDisk
            -- 値の付いた元の封筒と、宣言が一緒に届く
            got <- taking two (sentBefore <> declaration)
            erasures (recordNow got) `shouldBe` Set.singleton ref
            notArrived (recordNow got) `shouldBe` Set.empty
        withValues later `shouldBe` []

    it "設計書 2.6 中身のなかった値は、同じコミットがもう一度届いたら補う" do
        ((_, ref), whole) <- onDisk emptyDisk \store -> founded store >>= note "後から届く"
        bytes <- everythingIn whole
        let
            bare = Map.foldrWithKey putFile whole (Map.mapMaybe id (emptied <$> filesOf whole))
        withValues bare `shouldBe` []
        ((), later) <- onDisk bare \store -> do
            two <- opening store
            notArrived two `shouldBe` Set.singleton ref
            got <- taking two bytes
            notArrived (recordNow got) `shouldBe` Set.empty
            readValue (recordNow got) ref `shouldReturn` Right (Present (Written "後から届く"))
            answers (recordNow got) `shouldBe` answers two
        withValues later `shouldBe` [Written "後から届く"]

    it "FR-EYR-101 壊れたコミットは、同じものが届いたら直り、また書ける" do
        for_ [False, True] \packed -> do
            (r, whole) <- onDisk emptyDisk \store -> do
                r <- founded store >>= deposits 3
                if packed then pack r >>= outcome else pure r
            bytes <- everythingIn whole
            let
                path =
                    if packed
                        then foldr const "" (filesIn "book/packs/" whole)
                        else pathOf (nameFor whole (foldr const (rootOf r) (heads r)))
                broken = damageFile path spoil whole
            ((), _) <- onDisk broken \store -> do
                two <- openingWith custodian store >>= either (fail . show) (pure . result)
                length (troubles two) `shouldBe` 1
                got <- taking two bytes
                troubles (recordNow got) `shouldBe` []
                answers (recordNow got) `shouldBe` answers r
                _ <- says (recordNow got) (banking (Deposit 0 0 1) :| []) >>= outcome
                pure ()
            pure ()

    it "FR-EYR-015 同じ名前で中身の違うコミットは、両方を残して知らせる" do
        (r, base) <- onDisk emptyDisk \store -> founded store >>= deposits 1
        let
            sameName =
                (following base (rootOf r) (rootOf r) 0 (banking (Deposit 0 0 7))) {
                    bodyName = nameFor base (foldr const (rootOf r) (heads r))
                    }
        (twin, bytes) <- sealing "founder" sameName
        ((), _) <- onDisk base \store -> do
            two <- opening store
            got <- taking two [bytes]
            added got `shouldBe` Set.singleton twin
            toList (equivocal (recordNow got)) `shouldBe` [Set.insert twin (heads r)]
            later <- opening store
            equivocal later `shouldBe` equivocal (recordNow got)
            answers later `shouldBe` answers (recordNow got)
            both <-
                envelopesFor later maxBound (lackedBy later Set.empty) >>= either (fail . show) (pure . carried)
            length both `shouldBe` 3
        pure ()

    it "FR-EYR-066 利用側の関数が例外を投げたら、何も置かない" do
        (envelopes, base) <- chain 1
        ((), later) <- onDisk base \store -> do
            let
                breaking =
                    passbook {
                        decodeEvent = \e -> case decodeEvent passbook e of
                            Just (Banking (Deposit 0 0 1)) -> errorWithoutStackTrace "利用側の誤り"
                            act -> act
                        }
            r <- openRecord breaking custodian store >>= outcome
            result' <- importCommits r envelopes
            fmap (const ()) result' `shouldBe` Left RaisedOnImport
        filesOf later `shouldBe` filesOf base

    it "FR-EYR-092 開いた後にほかの書き手が進めていたら、何も置かずに断る" do
        (envelopes, base) <- chain 1
        ((), _) <- onDisk base \store -> do
            r <- opening store
            _ <- deposits 1 r
            result' <- importCommits r envelopes
            fmap (const ()) result' `shouldBe` Left Overtaken
        pure ()

    it "FR-EYR-045 1,000 件を取り込んでも、前からあるコミットを読み直さない" do
        (envelopes, base) <- chain 1000
        for_ [1, 1000] \n -> do
            ((), later) <- onDisk base \store -> do
                reads' <- newIORef (0 :: Int)
                let
                    counting = store {fetch = \path -> modifyIORef' reads' (+ 1) *> fetch store path}
                r <- opening counting
                writeIORef reads' 0
                got <- taking r (take n envelopes)
                Set.size (added got) `shouldBe` n
                readIORef reads' `shouldReturn` 0
                answers <$> opening store >>= (`shouldBe` answers (recordNow got))
            -- まとまって届いたものは、初めからまとめて置く
            length (filesIn "book/commits/" later) `shouldSatisfy` (<= 257)
    where
        lesser = custodyOf bookName (toList (sampleRecordKey 1))
        emptied bytes = case [c | c <- openings bytes] of
            [c] ->
                either
                    (const Nothing)
                    Just
                    (sealCommit theKey (nonceOf 9) (withoutValues (Set.fromList [0 .. 9]) c))
            _ -> Nothing
        openings bytes = stored (putFile "book/commits/x" bytes emptyDisk)
        theKey = maybe (errorWithoutStackTrace "鍵") id (sampleRecordKey 1)
