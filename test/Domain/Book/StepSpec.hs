{- | 届いた記録を当てる（eyrie の設計書 3.7・8.4）。

並行する二つの記録は、両方の順で当てて比べる。片方の順でも断れば競合になり、人が選ぶ。
-}
module Domain.Book.StepSpec (spec) where

import Control.Monad (foldM)
import Data.Foldable (for_, toList)
import Data.Functor ((<&>))
import Data.Maybe (fromMaybe)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Test.Hspec

import Data.Set qualified as Set

import Domain.Authority.Speaker (Speaker (..), speakerOf)
import Domain.Book
import Domain.Book.Account hiding (applyEvent, commandOf, decide)
import Domain.Book.Step
import Domain.Book.Step.Writers
import Domain.Event
import Domain.Label (LabelError (..), LabelEvent (..))
import Domain.Management.Tags (Axis (..), AxisRequirement (..))
import Domain.Redaction (RedactionEvent (..))
import Support.AppFixtures (bookCreated)
import Support.Fixtures
import Support.History
import Support.Stepping hiding (decided)

import Domain.Period.FiscalYear qualified as Period


-- | 同じ状態で書いた二つの記録を、両方の順で当てた結果。単独で当たらなければ、理由を返す。
concurrently
    :: Judged Int -> [DomainEvent] -> [DomainEvent] -> Either Refusal (Outcome, [Judged Int])
concurrently base x y = do
    afterX <- put base one
    afterY <- put base two
    pure case (put afterX two, put afterY one) of
        (Right a, Right b)
            | a == b -> (Together, [a])
            | otherwise -> (DependsOnOrder, [a, b])
        _ -> (Chosen, [])
    where
        one = (101, [], x)
        two = (102, [], y)


spec :: Spec
spec = describe "step" $ do
    created <- runIO bookCreated
    let
        base = nothingJudged {judgedBook = created}
        decided command state = either (error . show) id (decide command (judgedBook state))
        write command = decided command base
        account text = maybe (error (show text)) accountId (findAccountByCode text (bookChart created))
        cash = account "1111"
        owed = account "2012"
        outcome x y = fst <$> concurrently base x y
        renamed i text why' = AccountEvent (AccountRenamed i (codeOf i) text (reason why'))
        codeOf i = maybe (error "code") code (findAccount i (bookChart created))
        added n text under =
            WriteAccount
                (AddAccount (mkId n) (NewAccount text ("科目" <> text) (Just under) Nothing True False False False))
        folder n text under =
            WriteAccount
                (AddAccount (mkId n) (NewAccount text ("科目" <> text) (Just under) Nothing False False False False))
        above i = fromMaybe (error "parent") (parent =<< findAccount i (bookChart created))

    let
        record ((skipped, judged), seen) (header, events) =
            (\(more, next) -> ((skipped <> more, next), Set.insert (txId header) seen))
                <$> replay
                    ( Standpoint
                        (txId header)
                        (`Set.member` seen)
                        (fromMaybe (SaidToBe "system") (speakerOf (txActor header)))
                        (UTCTime (fromGregorian 2040 1 1) 43200)
                        (bookkeeping (txId header) judged)
                        (txId header)
                    )
                    (toList events)
                    judged

    describe "the book OWL has today" $
        for_ [("every kind but closes", richHistory), ("closes", closingHistory)] \(what, history) ->
            it ("accepts every covered record of the history of " <> what <> ", and reaches the same state") $ do
                recorded <- historyTxs <$> history
                (skipped, reached) <-
                    expectRight "every record" (foldM record (([], nothingJudged), Set.empty) recorded) <&> fst
                judgedBook reached `shouldBe` foldl' applyEvent emptyBookState (concatMap (toList . snd) recorded)
                -- 種類ごと対応したものは、一つも読み飛ばしていない
                filter isCovered skipped `shouldBe` []
                length (concatMap (toList . snd) recorded) - length skipped `shouldSatisfy` (> 60)

    describe "帳簿の設定" $ do
        let
            change new why' = write (ChangeBookSetting new (reason why'))
        it "asks when the same setting is changed to two values, or for two reasons" $ do
            outcome (change (RenameBook "甲") "改名") (change (RenameBook "乙") "改名") `shouldBe` Right Chosen
            outcome (change (RenameBook "甲") "改名") (change (RenameBook "甲") "誤字") `shouldBe` Right Chosen
        it "takes the same change once, and keeps both writers" $ do
            let
                x = change (RenameBook "甲") "改名"
            outcome x x `shouldBe` Right Together
            both <- expectRight "a record to apply" (foldM put base [(1, [], x), (2, [], x)])
            let
                next = decided (ChangeBookSetting (RenameBook "丙") why) both
            fmap judgedBook (put both (3, [1], next))
                `shouldBe` Left (OverwritesUnknown (SettingCell NameSetting))
            fmap (fmap (bookName . bookContents) . bookIdentity . judgedBook) (put both (3, [1, 2], next))
                `shouldBe` Right (Just "丙")
        it "takes changes of different settings together" $
            outcome (change (RenameBook "甲") "改名") (change (ChangeTimeZone "UTC") "移転")
                `shouldBe` Right Together
        it "does not take a change made without knowing one that was later undone" $ do
            let
                old = maybe "" (bookName . bookContents) (bookIdentity created)
                x = change (RenameBook "甲") "改名"
            first' <- expectRight "a record to apply" (put base (1, [], x))
            undone <-
                expectRight
                    "a record to apply"
                    (put first' (2, [1], decided (ChangeBookSetting (RenameBook old) why) first'))
            fmap judgedBook (put undone (3, [], change (RenameBook "乙") "改名"))
                `shouldBe` Left (OverwritesUnknown (SettingCell NameSetting))
        it "refuses a record that hides the value it replaces" $
            put base (1, [], [BookEvent (BookSettingChanged (RenameBook "うそ") (RenameBook "甲") why)])
                `shouldSatisfy` \case Left (DecidedOtherwise _ _) -> True; _ -> False
        it "refuses to create a second book" $
            fmap
                judgedBook
                (put base (1, [], [BookEvent (BookCreated book) | Just book <- [bookIdentity created]]))
                `shouldBe` Left (NotAllowed [BookAlreadyCreated])

    describe "勘定科目" $ do
        it "asks when one account is changed twice, even in different ways" $ do
            outcome [renamed cash "手許現金" "改名"] [renamed cash "小口現金" "改名"] `shouldBe` Right Chosen
            outcome
                [renamed cash "手許現金" "改名"]
                (write (WriteAccount (SetAxisRequirement cash DepartmentAxis AxisRequired why)))
                `shouldBe` Right Chosen
        it "takes the same change of an account once" $
            outcome [renamed cash "手許現金" "改名"] [renamed cash "手許現金" "改名"] `shouldBe` Right Together
        it "keeps the same writers when a third record, knowing one of two equal changes, repeats it" $ do
            let
                x = [renamed cash "手許現金" "改名"]
                again = (3, [1], x)
                beside = (2, [], x)
            one <- expectRight "the first change" (put base (1, [], x))
            foldM put one [beside, again] `shouldBe` foldM put one [again, beside]
            fmap judgedBook (foldM put one [beside, again]) `shouldBe` Right (judgedBook one)
        it "takes changes of different accounts together" $
            outcome [renamed cash "手許現金" "改名"] [renamed owed "未払" "改名"] `shouldBe` Right Together
        it "takes two new subaccounts of one account together, and a new one beside a rename" $ do
            let
                sub n text = write (WriteAccount (AddSubaccount cash (mkId n) text "内訳"))
            outcome (sub 1 "01") (sub 2 "02") `shouldBe` Right Together
            outcome (sub 1 "01") [renamed cash "手許現金" "改名"] `shouldBe` Right Together
            outcome (sub 1 "01") (sub 2 "01") `shouldBe` Right Chosen
        it "asks when two accounts take one code, by adding or by renaming" $ do
            outcome (write (added 1 "9001" (above cash))) (write (added 2 "9001" (above owed)))
                `shouldBe` Right Chosen
            outcome
                (write (added 1 "9001" (above cash)))
                [AccountEvent (AccountRenamed cash "9001" "現金" why)]
                `shouldBe` Right Chosen
        it "asks when an account is retired while another is put under it" $ do
            withFolder <-
                expectRight "a record to apply" (put base (1, [], write (folder 1 "9000" (above cash))))
            let
                known events = (1 : [], events)
                retire = decided (WriteAccount (DeactivateAccount (mkId 1) why)) withFolder
                under = decided (added 2 "9001" (mkId 1)) withFolder
                move = decided (WriteAccount (MoveAccount cash (mkId 1) why)) withFolder
                orders x y =
                    [ foldM put withFolder [(n, ks, e) | (n, (ks, e)) <- zip [2 ..] (map known p)] | p <- [[x, y], [y, x]]
                    ]
            [() | Right _ <- orders retire under] `shouldBe` []
            [() | Right _ <- orders retire move] `shouldBe` []
        it "asks when two moves would put each account under the other" $ do
            folders <-
                expectRight
                    "records to apply"
                    ( foldM
                        put
                        base
                        [(1, [], write (folder 1 "9000" (above cash))), (2, [], write (folder 2 "9100" (above cash)))]
                    )
            let
                under a b = decided (WriteAccount (MoveAccount (mkId a) (mkId b) why)) folders
                orders =
                    [ foldM put folders [(3, [1, 2], x), (4, [1, 2], y)]
                    | (x, y) <- [(under 1 2, under 2 1), (under 2 1, under 1 2)]
                    ]
            [() | Right _ <- orders] `shouldBe` []
        it "refuses an account whose element is not its parent's" $
            case write (added 1 "9001" (above cash)) of
                [AccountEvent (AccountAdded a)] -> do
                    put base (1, [], [AccountEvent (AccountAdded a)]) `shouldSatisfy` either (const False) (const True)
                    put base (1, [], [AccountEvent (AccountMoved cash (above owed) why)])
                        `shouldSatisfy` \case Left (NotAllowed _) -> True; _ -> False
                other -> expectationFailure (show other)

    describe "会計年度" $ do
        let
            year (y, m) (y', m', d') = write (WritePeriod (Period.AddFiscalYear (fromGregorian y m 1) (fromGregorian y' m' d')))
        it "takes the same year once" $
            outcome (year (2028, 1) (2028, 12, 31)) (year (2028, 1) (2028, 12, 31)) `shouldBe` Right Together
        it "asks when two years overlap" $
            outcome (year (2028, 1) (2028, 12, 31)) (year (2028, 1) (2028, 3, 31)) `shouldBe` Right Chosen
        it "takes the year before and the year after together" $
            outcome (year (2026, 1) (2026, 12, 31)) (year (2028, 1) (2028, 12, 31)) `shouldBe` Right Together

    it "refuses a label whose target record is not in the book, instead of taking it unchecked" $ do
        recorded <- historyTxs <$> richHistory
        let
            labels = [(name, tx) | (_, events) <- recorded, LabelEvent (LabelAttached name tx) <- toList events]
        for_ labels \(name, tx) ->
            put base (1, [], [LabelEvent (LabelAttached name tx)])
                `shouldBe` Left (NotAllowed [BookLabelError (UnknownLabelTarget tx)])
        null labels `shouldBe` False
    where
        isCovered = \case
            ClearingEvent _ -> True
            ClosingEvent _ -> True
            FactEvent _ -> True
            EvidenceEvent _ -> True
            PreservationEvent _ -> True
            IngestionEvent _ -> True
            ReconciliationEvent _ -> True
            AssetEvent _ -> True
            CounterpartyEvent _ -> True
            OfficeEvent _ -> True
            JournalTemplateEvent _ -> True
            ManagementEvent _ -> True
            ContractEvent _ -> True
            DeadlineEvent _ -> True
            TaxpayerEvent _ -> True
            ProductionProjectEvent _ -> True
            RoyaltyEvent _ -> True
            LifecycleEvent _ -> True
            AgentEvent _ -> True
            StorageEvent _ -> True
            ReportEvent _ -> True
            RedactionEvent (OriginalRedacted {}) -> True
            TaxEvent _ -> True
            LegalRuleEvent _ -> True
            TaxReturnEvent _ -> True
            _ -> False
