{- | 途中で止まることと、電源断（設計書 4.3、4.7、NFR-EYR-012）。

ファイルの操作を一つずつ数え、そのすべてで、直前と直後に止める・失敗させる。止まった後は、同期していないものを失わせる。
-}
module RecoverySpec (spec) where

import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec
import Test.QuickCheck (generate)

import Data.Map.Strict qualified as Map

import Eyrie
import Eyrie.Testing.Bank
import Eyrie.Testing.Disk
import Eyrie.Testing.Passbook
import Passbooks
import Sharing


spec :: Spec
spec = describe "途中で止まる" do
    it "FR-EYR-041 FR-EYR-042 EI-5 記録を作る" do
        (whole, _) <- onDisk emptyDisk founded
        survives emptyDisk (fmap (fmap result) . foundedOn) \done reopened -> do
            fmap size' reopened `shouldSatisfy` (`elem` [Nothing, Just (size' whole)])
            agree done reopened

    it "FR-EYR-041 FR-EYR-042 EI-5 追記する" do
        (start', disk) <- onDisk emptyDisk \store -> founded store >>= deposits 2
        survives disk (`thenSays` (banking (Deposit 0 0 7) :| [])) \done reopened -> do
            fmap size' reopened `shouldSatisfy` (`elem` [Just (size' start'), Just (size' start' + 1)])
            agree done reopened

    it "FR-EYR-043 EI-1 まとめる" do
        (start', disk) <- onDisk emptyDisk \store -> fst <$> (founded store >>= deposits 3 >>= note "残す")
        survives
            disk
            ( \store ->
                openingWith custodian store
                    >>= either (pure . Left . show) (fmap (either (Left . show) (Right . result)) . pack . result)
            )
            \_ reopened ->
                fmap answers reopened `shouldBe` Just (answers start')

    it "FR-EYR-031 EI-5 EI-7 抹消する。ばらばらのファイルでも、まとめた後でも" do
        for_ [pure, (>>= outcome) . pack] \arranged -> do
            (target, disk) <- onDisk emptyDisk \store -> do
                (r, target) <- founded store >>= note "消す"
                (r', _) <- note "残す" r
                target <$ arranged r'
            survives disk (`thenSays` (erasing target :| [])) \done reopened -> do
                agree done reopened
                for_ reopened \r -> notArrived r `shouldBe` mempty
            -- 宣言が残っていれば、開き直した後のディスクに値はない
            everyEnd disk (`thenSays` (erasing target :| [])) \_ end -> do
                (r, later) <- onDisk end opening
                (Written "消す" `elem` withValues later) `shouldBe` (target `notElem` erasures r)
                Written "残す" `elem` withValues later `shouldBe` True

    it "FR-EYR-045 EI-1 EI-5 取り込む。止まっても履歴は閉じていて、もう一度取り込めば、すべて入る" do
        (envelopes, base) <- chain 3
        whole <- fst <$> onDisk base \store -> opening store >>= (`taking` envelopes)
        let
            importing store =
                openingWith custodian store >>= \case
                    Left failure -> pure (Left (show failure))
                    Right (Done r _) -> either (Left . show) (Right . recordNow . result) <$> importCommits r (reverse envelopes)
        survives base importing agree
        everyEnd base importing \_ end -> do
            (again, _) <- onDisk end \store -> opening store >>= (`taking` envelopes)
            answers (recordNow again) `shouldBe` answers (recordNow whole)

    it "EI-1 止まった後の続き（開くときの作業）の途中で、もう一度止まる" do
        (start', disk) <- onDisk emptyDisk \store -> fst <$> (founded store >>= deposits 1 >>= note "残す")
        calm <- withDisk NoMishap disk \store -> opening store >>= pack
        halves <-
            traverse
                (\n -> leaves <$> withDisk (StopBefore n) disk (\store -> opening store >>= pack))
                [0 .. operations calm]
        for_ halves \half ->
            survives half (fmap (fmap result) . openingWith custodian) \_ reopened ->
                fmap answers reopened `shouldBe` Just (answers start')
    where
        size' = Map.size . judgements . calculated
        -- 成功を返したら、開き直しても同じ答えになる
        agree done reopened = for_ done \r -> fmap answers reopened `shouldBe` Just (answers r)
        thenSays store acts =
            openingWith custodian store >>= \case
                Left failure -> pure (Left (show failure))
                Right (Done r _) -> either (Left . show) (Right . result) <$> says r acts


-- | どこで止まっても、開き直せて、条件を満たす。
survives
    :: Disk
    -> (Store -> IO (Either e Passbook))
    -> (Maybe Passbook -> Maybe Passbook -> Expectation)
    -> Expectation
survives disk act check = everyEnd disk act \done end -> do
    (reopened, _) <- onDisk end (openingWith custodian)
    case reopened of
        Left NothingThere -> check done Nothing
        Left other -> expectationFailure (show other)
        Right (Done r _) -> do
            troubles r `shouldBe` []
            check done (Just r)


everyEnd :: Disk -> (Store -> IO (Either e a)) -> (Maybe a -> Disk -> Expectation) -> Expectation
everyEnd disk act check = do
    calm <- withDisk NoMishap disk act
    either (const False) (either (const False) (const True)) (answer calm) `shouldBe` True
    for_ [kind n | n <- [0 .. operations calm], kind <- [StopBefore, StopAfter, FullAt, FaultAt]] \mishap -> do
        end <- withDisk mishap disk act
        let
            done = either (const Nothing) (either (const Nothing) Just) (answer end)
        check done (leaves end)
        for_ [1 .. 3 :: Int] \_ -> generate (loseUnsynced (leaves end)) >>= check done
