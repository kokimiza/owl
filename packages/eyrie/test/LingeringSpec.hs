-- | 履歴に入れずに置いた写しに残る値と、値を除けない記録の受け渡し（設計書 4.5、11.8）。
module LingeringSpec (spec) where

import Data.ByteString (ByteString)
import Data.IORef
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Exchanging
import Eyrie
import Eyrie.Digest (standardMethods)
import Eyrie.Format.Commit hiding (Commit)
import Eyrie.Record (Done (..))
import Eyrie.Store
import Eyrie.Testing.Bank
import Eyrie.Testing.Disk
import Eyrie.Testing.Passbook
import FormatSamples (expected, nonceOf)
import Passbooks
import Placing
import Sharing


spec :: Spec
spec = describe "抹消の漏れ" do
    it "EI-7 隔離した写しにある値も消す。関わりのない隔離は残す" do
        (target, disk) <- quarantining
        withValues disk `shouldMatchList` [Written "消す", Written "消す", Written "残す"]
        (_, later) <- onDisk disk \store -> opening store >>= (`says` (erasing target :| [])) >>= outcome
        withValues later `shouldBe` [Written "残す"]
        length (filesIn Refused later) `shouldBe` 2

    it "EI-7 隔離した写しを消す前に止まっても、次に開いたときに消す" do
        (target, disk) <- quarantining
        (_, erased) <- onDisk disk \store -> opening store >>= (`says` (erasing target :| [])) >>= outcome
        let
            quarantined' = Map.restrictKeys (filesOf disk) (Set.fromList (filesIn Refused disk))
        (_, later) <- onDisk (Map.foldrWithKey putFile erased quarantined') opening
        withValues later `shouldBe` [Written "残す"]

    it "EI-7 鍵がなくて開けない写しは、数を知らせる。鍵が届いたら、調べ直して消す" do
        (target, disk) <- lockedAway
        ((), declaredOn) <- onDisk disk \store -> do
            r <- openingWith firstKey store >>= outcome
            length (waiting r) `shouldBe` 2
            Done r' warned <- says r (erasing target :| []) >>= either (fail . show) pure
            warned `shouldBe` [ErasureUnchecked 1]
            -- 知らせるのは、宣言したときと、開いたとき。記録のたびには調べ直さない
            _ <- says r' (banking (Deposit 0 0 1) :| []) >>= outcome
            pure ()
        withValues declaredOn `shouldBe` [Written "消す"]
        (reopened, still) <- onDisk declaredOn (openingWith firstKey)
        either (fail . show) (pure . warnings) reopened >>= (`shouldBe` [ErasureUnchecked 1])
        (r, later) <- onDisk still opening
        withValues later `shouldBe` []
        length (waiting r) `shouldBe` length (filesIn Waiting later)

    it "EI-7 宣言の後で、開けない写しが届いたら、数を知らせる" do
        (target, base) <- onDisk emptyDisk \store -> snd <$> (founded store >>= note "消す")
        copy <- traverse (underSecondKey 5) (takeCommit target base)
        ((), _) <- onDisk base \store -> do
            r <- openingWith firstKey store >>= outcome
            r' <- says r (erasing target :| []) >>= outcome
            Done _ warned <- importCommits r' copy >>= either (fail . show) pure
            warned `shouldBe` [ErasureUnchecked 1]
        pure ()

    it "EI-7 値を除けない記録と、その子孫だけを渡さず、ほかは渡して知らせる" do
        (target, base) <- onDisk emptyDisk \store -> snd <$> (founded store >>= note "消す")
        hello <-
            fst <$> onDisk (onlyRoot base) \store ->
                opening store >>= \r -> greet r (theDeputy r) >>= either (fail . show) (pure . toSend)
        -- 値に関わらない分岐もある
        (_, apart) <- onDisk (onlyRoot base) \store -> do
            r <- opening store
            saysAs "deputy" (theDeputy r) r (rootOf r) (banking (Deposit 0 0 7) :| []) >>= outcome
        (_, erased) <- onDisk (Map.foldrWithKey putFile base (filesOf apart)) \store -> do
            r <- opening store
            saysAs "founder" (theFounder r) r (valueIn target) (erasing target :| []) >>= outcome
        -- 値の付いた元のファイルが戻り、消す作業ができないまま開いた書き手
        ((), _) <- onDisk (Map.foldrWithKey putFile erased (filesOf base)) \store -> do
            inside <- exclusively store \_ -> openingWith custodian store
            r <- either (fail . show) (either (fail . show) (pure . result)) inside
            let
                wanted = lackedBy r (Set.singleton (rootOf r))
                gather ids =
                    envelopesFor r 1 ids >>= either (fail . show) \batch ->
                        if null (remaining batch) then pure [batch] else (batch :) <$> gather (remaining batch)
            length wanted `shouldBe` 3
            whole <- gather wanted
            (length (foldMap carried whole), foldMap withheld whole) `shouldBe` (3, [])
            -- 値のある記録だけが壊れて、開けない
            _ <-
                exclusively store \w ->
                    traverse (replace w (CommitFile (nameFor base (valueIn target))) . spoil) (takeCommit target base)
            one <- envelopesFor r maxBound wanted >>= either (fail . show) pure
            (length (carried one), withheld one, remaining one) `shouldBe` (1, [valueIn target], [])
            parts <- gather wanted
            (foldMap carried parts, foldMap withheld parts) `shouldBe` (carried one, [valueIn target])
            sent <- newIORef []
            Done () warned <-
                respond r (theFounder r) (theDeputy r) smallestLimit hello (\parcel -> modifyIORef' sent (parcel :))
                    >>= either (fail . show) pure
            warned `shouldBe` [ErasureWithheld [valueIn target]]
            foldMap commitsOf <$> readIORef sent >>= (`shouldBe` carried one)
        pure ()
    where
        firstKey = custodyOf bookName [expected "鍵" (sampleRecordKey 1)]
        -- 同じ記録を、偽りの署名で先に受け取った。ほかの記録の偽物と、読めないものも隔離されている
        quarantining = do
            (r, base) <- onDisk emptyDisk founded
            let
                memo n text = numbered n (following base (rootOf r) (rootOf r) 0 (noting text))
            (target, good) <- sealing "founder" (memo 71 "消す")
            (_, forged) <- sealing "deputy" (memo 71 "消す")
            (_, unrelated) <- sealing "deputy" (memo 72 "残す")
            (_, disk) <- onDisk base \store -> do
                r' <- opening store
                got <- taking r' [forged, unrelated, "junk"]
                length (turnedAway got) `shouldBe` 3
                taking (recordNow got) [good]
            pure (ValueRef target 0, disk)
        -- 同じ記録が、持っていない鍵で封をして届いた。値に関わらない、開けないものもある
        lockedAway = do
            (target, base) <- onDisk emptyDisk \store -> do
                (r, target) <- founded store >>= note "消す"
                target <$ (says r (banking (Deposit 0 0 3) :| []) >>= outcome)
            others <- traverse (underSecondKey 6) ([e | (i, e) <- sealedIn base, i /= valueIn target])
            copy <- traverse (underSecondKey 5) (takeCommit target base)
            (_, disk) <- onDisk base \store -> do
                r <- openingWith firstKey store >>= outcome
                importCommits r (copy <> take 1 others) >>= outcome
            pure (target, disk)
        takeCommit target disk = [e | (i, e) <- sealedIn disk, i == valueIn target]


-- | 同じ記録を、二つ目の鍵で封をし直す。
underSecondKey :: Int -> ByteString -> IO ByteString
underSecondKey n bytes = do
    commit <-
        either
            (fail . show)
            pure
            (openCommit standardMethods (expected "鍵" (sampleRecordKey 1)) bookName bytes)
    either (fail . show) pure (sealCommit (expected "鍵" (sampleRecordKey 2)) (nonceOf n) commit)
