-- | 登録された端末を名乗る者（要件定義書 4.4）。相手の認証ではなく、履歴に入れるときの検査だけで断れることを確かめる。
module ImpostorSpec (spec) where

import Data.ByteString (ByteString)
import Data.Foldable (for_, traverse_)
import Data.List (permutations)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Eyrie
import Eyrie.Format.Body
import Eyrie.Record (Done (..))
import Eyrie.Testing.Bank
import Eyrie.Testing.Disk
import Eyrie.Testing.Passbook
import Passbooks
import Placing
import Sharing


spec :: Spec
spec = describe "登録された端末を名乗る者" do
    it "FR-EYR-027 違う鍵で署名した記録は、登録と一緒に届いても、先に届いても、後から届いても、履歴に入らない" do
        (before', enrolment, whole, h) <- enrolled
        let
            writing n = numbered n (following whole h h 0 (banking (Deposit 0 0 5)))
        (forged, bad) <- sealing "thief" (writing 71)
        (honest, good) <- sealing "phone" (writing 72)
        for_ (permutations [enrolment, bad, good]) \order ->
            for_ [[order], map pure order] \parcels -> do
                ((), later) <- onDisk before' \store -> do
                    r <-
                        opening store >>= \r -> foldl' (\earlier parcel -> earlier >>= (`given` parcel)) (pure r) parcels
                    judgementOf (calculated r) honest `shouldBe` Just Adopted
                    judgementOf (calculated r) forged `shouldBe` Nothing
                    [i | held <- Map.elems (waiting r), Just i <- [heldAs held]] `shouldBe` []
                (again, _) <- onDisk later opening
                Map.member forged (judgements (calculated again)) `shouldBe` False

    it "FR-EYR-014 名乗った時刻は、採否に関わらない。失効した端末の記録は、どの時刻でも、どの順でも除外する" do
        (_, disk) <- onDisk emptyDisk founded
        (whole, r) <- (\(r, d) -> (d, r)) <$> onDisk disk opening
        h <- sole r
        ((), dismissed) <- onDisk disk \store -> do
            now <- opening store
            _ <- says now (dismissing now) >>= outcome
            pure ()
        envelopes <- everythingIn dismissed
        let
            told n time = case numbered n (following whole h h 1 (banking (Deposit 0 0 5))) of
                body
                    | EventsBody by new parent acts _ <- bodyContent body ->
                        body {bodyContent = EventsBody by new parent acts (Written time)}
                body -> body
        backdated <-
            traverse
                (\(n, time) -> sealing "deputy" (told n time))
                [(81, "2020-01-01T00:00:00Z"), (82, "2026-12-28T00:00:00Z"), (83, "2099-01-01T00:00:00Z")]
        for_ (permutations (drop 1 envelopes <> map snd backdated)) \order -> do
            ((), _) <- onDisk disk \store -> do
                after' <-
                    opening store >>= \start -> foldl' (\earlier e -> earlier >>= (`given` [e])) (pure start) order
                traverse_ (\(i, _) -> judgementOf (calculated after') i `shouldSatisfy` any isBeyond) backdated
            pure ()

    it "ほかの形式の封筒は、読めないものとして履歴に入れない" do
        (_, disk) <- onDisk emptyDisk founded
        ((), _) <- onDisk disk \store -> do
            r <- opening store
            Done got _ <-
                importCommits r ["{\"v\":3,\"kind\":\"tx\",\"events\":[]}", "OWLO\1\0\0\0", ""]
                    >>= either (fail . show) pure
            added got `shouldBe` Set.empty
            answers (recordNow got) `shouldBe` answers r
            length (turnedAway got) `shouldBe` 3
        pure ()
    where
        isBeyond = \case
            BeyondBoundary _ -> True
            _ -> False


given :: Passbook -> [ByteString] -> IO Passbook
given r = fmap recordNow . taking r


-- | 端末 @phone@ を登録する前のディスク、その登録の封筒、登録した後のディスク、登録のコミット。
enrolled :: IO (Disk, ByteString, Disk, CommitId)
enrolled = do
    (_, before') <- onDisk emptyDisk founded
    known <- everythingIn before'
    (h, whole) <- onDisk before' \store -> do
        r <- opening store
        says r (governing (Enrol (Enrolment (Set.singleton Write) Nothing ItsSignature)) "phone" :| [])
            >>= outcome
            >>= sole
    enrolment <- filter (`notElem` known) <$> everythingIn whole
    case enrolment of
        [one] -> pure (before', one, whole, h)
        _ -> fail "登録の封筒が一つではない"
