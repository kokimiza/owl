-- | プレゼンター：入力欄・ユースケース・保存の失敗の表示（11.5, UX-012, NFR-SEC-007, E-STO-001/002/004）。
module Interface.Presenter.FailureSpec (spec) where

import Data.Data (dataTypeConstrs, dataTypeOf, showConstr)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isNothing)
import Data.Text (Text)
import Test.Hspec

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Application.Command.Env (Committed (..))
import Application.Command.Error (AppError (..))
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Transaction.RecordTransaction
import Domain.Book (BookError (..), BookState)
import Domain.Book.Account (Side (..))
import Domain.Shared.Id (Id (..))
import Infrastructure.OpenBook (Failure (..), StoreError (..), StoreReason (..))
import Interface.Catalog.Failure.Rule (findRuleCode)
import Interface.Catalog.Language (Language (..))
import Interface.Catalog.Transaction.RecordTransaction (transactionFieldLabel)
import Interface.Controller.Form (FieldError (..), FieldProblem (..))
import Interface.Controller.Transaction.RecordTransaction (TransactionField (..))
import Interface.Presenter.Failure
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Support.AppFixtures

import Domain.Clearing.Clearing qualified as Clearing
import Domain.Contract qualified as Contract
import Domain.Contract.Apportionment qualified as Apportionment
import Domain.Contract.CounterpartySchedule qualified as CounterpartySchedule
import Domain.Contract.Schedule qualified as Contract
import Domain.Contract.Settlement qualified as Contract
import Domain.Decision qualified as Decision
import Domain.Ledger.Journal qualified as Journal
import Domain.Master.Counterparty qualified as Counterparty
import Domain.Master.JournalTemplate qualified as Template
import Domain.Master.Office qualified as Office


-- | 記録を拒否された通知（拒否されなければテストの失敗）。
refusedNotice :: Language -> BookState -> RecordTransactionRequest -> IO Notice
refusedNotice lang s request = case recordTransaction (envOn 3) s request of
    Left failure -> pure (presentFailure lang (labelsFor s) (Refused failure))
    Right _ -> do
        expectationFailure "expected the request to be refused"
        pure (Notice Failed [])


count :: Text -> Notice -> Int
count word = length . filter (word `T.isInfixOf`) . noticeLines


spec :: Spec
spec = do
    keyStoreSpec
    decisionSpec
    contractSpec
    reasonSpec
    describe "presentFieldErrors" $ do
        it "names each unreadable field and what it accepts" $ do
            let
                notice =
                    presentFieldErrors
                        English
                        (transactionFieldLabel English)
                        [FieldError DateField NotADate, FieldError PostField (NotOneOf ["はい", "いいえ"])]
            noticeTone notice `shouldBe` Failed
            all (`mentions` notice) ["Transaction date", "Post", "はい", "いいえ"] `shouldBe` True
        it "UX-019 names the fields in Japanese but keeps the words to type as they are" $ do
            let
                notice =
                    presentFieldErrors
                        Japanese
                        (transactionFieldLabel Japanese)
                        [FieldError DateField NotADate, FieldError PostField (NotOneOf ["はい", "いいえ"])]
            all (`mentions` notice) ["取引日", "確定する", "はい", "いいえ"] `shouldBe` True
            notice `shouldNotSatisfy` mentions "Date"

    describe "11.5 UX-012 業務規則による拒否：コード・何が・なぜ・どう直すか" $ do
        it "E-ACC-002 names the line and the summary account, why it is refused and how to fix it" $ do
            s <- bookCreated
            notice <-
                refusedNotice
                    English
                    s
                    purchase {rtLines = simpleLine Debit "10" 100000 :| [simpleLine Credit "2012" 100000]}
            noticeTone notice `shouldBe` Failed
            all (`mentions` notice) ["E-ACC-002", "Line 1", "10 流動資産", "Why:", "Fix:", "postable"]
                `shouldBe` True
            notice `shouldNotSatisfy` mentions "AggregateAccountOnLine"
            notice `shouldNotSatisfy` mentions "BookDecisionError"
        it "UX-019 explains the same refusal in Japanese" $ do
            s <- bookCreated
            notice <-
                refusedNotice
                    Japanese
                    s
                    purchase {rtLines = simpleLine Debit "10" 100000 :| [simpleLine Credit "2012" 100000]}
            all (`mentions` notice) ["E-ACC-002", "明細 1", "10 流動資産", "理由：", "直し方："] `shouldBe` True
        it "explains each line that uses a summary account" $ do
            s <- bookCreated
            notice <-
                refusedNotice
                    English
                    s
                    purchase {rtLines = simpleLine Debit "10" 100000 :| [simpleLine Credit "10" 100000]}
            count "E-ACC-002" notice `shouldBe` 2
            all (`mentions` notice) ["Line 1", "Line 2"] `shouldBe` True
        it "shows the same problem once" $ do
            let
                e = Id (UUID.fromWords64 0x0196000000007001 0x8000000000000001)
                problem = BookJournalError (Journal.NotPosted e)
                notice = presentFailure English plainLabels (Refused (Rejected [problem, problem]))
            count "Why:" notice `shouldBe` 1
        it "NFR-SEC-007 does not show the identifiers' full values" $ do
            let
                uuid = UUID.fromWords64 0x0196000000007001 0x8000000000000001
                e = Id uuid
                notice =
                    presentFailure
                        English
                        plainLabels
                        (Refused (Rejected [BookJournalError (Journal.HasActiveAdjustments e [e])]))
            noticeTone notice `shouldBe` Failed
            notice `shouldNotSatisfy` mentions (UUID.toText uuid)
            notice `shouldNotSatisfy` mentions "HasActiveAdjustments"
        it "NFR-SEC-007 does not echo the text the domain received" $ do
            c <- expectCommitted . (\s -> recordTransaction (envOn 2) s purchase) =<< bookCreated
            notice <-
                refusedNotice
                    English
                    (committedState c)
                    purchase {rtLines = simpleLine Debit "1111" 0 :| [simpleLine Credit "2012" 0]}
            notice `shouldNotSatisfy` mentions "機材"
        it "keeps the rule's name for a refusal without its own explanation yet" $
            presentFailure English plainLabels (Refused (Rejected [BookNotCreated]))
                `shouldSatisfy` mentions "BookNotCreated"
        it
            "E-MST-009 FR-MST-004 explains the refusals of master data without showing the names of the rules"
            $ do
                let
                    i = Id UUID.nil
                    refusedWith lang problem = presentFailure lang plainLabels (Refused (Rejected [problem]))
                    cases =
                        [ (BookOfficeError Office.BlankOfficeName, "E-MST-009", "BlankOfficeName")
                        , (BookOfficeError Office.InvalidOfficeDates, "E-MST-002", "InvalidOfficeDates")
                        , (BookCounterpartyError (Counterparty.CounterpartyAlreadyInactive i), "E-MST-013", "AlreadyInactive")
                        , (BookJournalTemplateError Template.NoCreditTemplateLine, "E-MST-015", "NoCredit")
                        , (BookJournalTemplateError (Template.MissingAmountOnTemplateLine 2), "E-MST-024", "MissingAmount")
                        ]
                for_ cases \(problem, code, rule) -> do
                    refusedWith English problem `shouldSatisfy` \n -> all (`mentions` n) [code, "Why:", "Fix:"]
                    refusedWith Japanese problem `shouldSatisfy` \n -> all (`mentions` n) [code, "理由：", "直し方："]
                    refusedWith English problem `shouldNotSatisfy` mentions rule
                refusedWith English (BookJournalTemplateError (Template.MissingAmountOnTemplateLine 2))
                    `shouldSatisfy` mentions "--amount 2=AMOUNT"
        it "E-CLR-005 C5 shows the code, the invariant and how to fix a rule of another context" $ do
            let
                problem = BookClearingError (Clearing.AlreadyCancelled (Id UUID.nil))
                notice = presentFailure English plainLabels (Refused (Rejected [problem]))
            all (`mentions` notice) ["E-CLR-005", "AlreadyCancelled", "C5", "Why:", "Fix:"]
                `shouldBe` True
            -- 値（識別子）は出さない（NFR-SEC-007）
            notice `shouldNotSatisfy` mentions (UUID.toText UUID.nil)
        it "UX-019 explains a rule of another context in Japanese" $
            presentFailure
                Japanese
                plainLabels
                (Refused (Rejected [BookClearingError (Clearing.AlreadyCancelled (Id UUID.nil))]))
                `shouldSatisfy` mentions "規則 AlreadyCancelled（C5）"

    describe "11.5 UX-012 入力の詰め替えの失敗" $ do
        it "E-JNL-003 names the account code that does not exist and how to fix it" $ do
            let
                notice = presentFailure English plainLabels (Refused (InvalidRequest [UnknownAccountCode "9999"]))
            all (`mentions` notice) ["E-JNL-003", "9999", "Fix:"] `shouldBe` True
            notice `shouldNotSatisfy` mentions "UnknownAccountCode"
        it "UX-019 explains it in Japanese" $
            presentFailure Japanese plainLabels (Refused (InvalidRequest [UnknownAccountCode "9999"]))
                `shouldSatisfy` mentions "直し方："

    describe "保存の失敗" $ do
        it
            "E-STO-001 E-STO-002 E-STO-004 says how to recover when the book is locked, changed on disk or diverged"
            $ do
                presentFailure English plainLabels (NotSaved (Stale [] [])) `shouldSatisfy` mentions "reopen"
                presentFailure English plainLabels (NotSaved (Locked "tx" Nothing)) `shouldSatisfy` mentions "again"
                presentFailure English plainLabels Diverged `shouldSatisfy` mentions "diverged"
                map
                    (noticeTone . presentFailure English plainLabels)
                    [NotSaved (Stale [] []), Diverged, Refused NothingToRecord]
                    `shouldBe` replicate 3 Failed
        it "UX-019 explains a failure in Japanese when chosen" $
            presentFailure Japanese plainLabels Diverged `shouldSatisfy` mentions "分岐"


reasonSpec :: Spec
reasonSpec = describe "UX-019 store failure reasons are worded in the chosen language" $ do
    it "explains a known reason in English without Japanese" $ do
        let
            notice =
                presentFailure
                    English
                    plainLabels
                    (NotSaved (StoreFailed DivergedKeyRotationRefused))
        notice `shouldSatisfy` mentions "diverged"
        notice `shouldNotSatisfy` mentions "分岐"
    it "explains the same reason in Japanese" $
        presentFailure Japanese plainLabels (NotSaved (StoreFailed DivergedKeyRotationRefused))
            `shouldSatisfy` mentions "分岐したままの帳簿では鍵を更新しません"
    it "keeps external detail as it is" $
        presentFailure English plainLabels (NotSaved (StoreFailed (ExternalReason "disk full")))
            `shouldSatisfy` mentions "disk full"


decisionSpec :: Spec
decisionSpec = describe "11.5 UX-012 decision rules" $ do
    it "every rule has a code, so that its explanation is shown instead of its name" $
        [ name
        | kind <- dataTypeConstrs (dataTypeOf Decision.ChangeCategoryRequired)
        , let
            name = T.pack (showConstr kind)
        , name /= "DecisionPostingError"
        , isNothing (findRuleCode name)
        ]
            `shouldBe` []
    it "C1 says how to give the category of a change" $ do
        let
            notice =
                presentFailure
                    Japanese
                    plainLabels
                    (Refused (Rejected [BookDecisionError Decision.ChangeCategoryRequired]))
        all (`mentions` notice) ["E-CHG-001", "変更の区分", "--change", "estimate", "none"] `shouldBe` True
        mentions "ChangeCategoryRequired" notice `shouldBe` False


contractSpec :: Spec
contractSpec = describe "11.5 UX-012 contract rules" $ do
    it "every rule has a code, so that its explanation is shown instead of its name" $
        [ name
        | kinds <-
            [ dataTypeConstrs (dataTypeOf Contract.BlankContractTitle)
            , dataTypeConstrs (dataTypeOf Contract.RatesNotInOrder)
            , dataTypeConstrs (dataTypeOf (CounterpartySchedule.StatedOutOfOrder 1))
            , dataTypeConstrs (dataTypeOf Apportionment.NotWholeCalendarMonths)
            , dataTypeConstrs (dataTypeOf (Contract.NothingOwed Contract.OpeningInterest))
            ]
        , kind <- kinds
        , let
            name = T.pack (showConstr kind)
        , name
            `notElem` ["TermsRejected", "SettlementRejected", "ApportionmentRejected", "CounterpartyScheduleRejected"]
        , isNothing (findRuleCode name)
        ]
            `shouldBe` []
    it "PS4 explains why terms whose principal never shrinks are refused" $ do
        let
            notice =
                presentFailure
                    Japanese
                    plainLabels
                    ( Refused
                        ( Rejected
                            [BookContractError (Contract.TermsRejected (Contract.PrincipalNotReduced (Contract.Installment 3)))]
                        )
                    )
        all (`mentions` notice) ["E-SCH-016", "3 回目", "元本が減りません", "直し方"] `shouldBe` True
        mentions "PrincipalNotReduced" notice `shouldBe` False


keyStoreSpec :: Spec
keyStoreSpec = describe "E-CRY-001 key store unavailable" $ do
    it "explains the Secret Service requirement instead of showing the raw error" $ do
        let
            notice =
                presentFailure
                    Japanese
                    plainLabels
                    (NotSaved (StoreFailed KeyStoreUnavailableReason))
        all (`mentions` notice) ["Secret Service", "gnome-keyring", "平文"] `shouldBe` True
        count "StoreFailed" notice `shouldBe` 0
    it "suggests a retry before anything else, since the store may have failed only once" $
        presentFailure Japanese plainLabels (NotSaved (StoreFailed KeyStoreUnavailableReason))
            `shouldSatisfy` mentions "もう一度"
    it "E-CRY-002 shows each missing record key name and suggests synchronization" $
        for_ [(Japanese, "同期"), (English, "Sync")] \(lang, hint) -> do
            let
                names = [T.replicate 64 "a", T.replicate 64 "b"]
                notice = presentFailure lang plainLabels (NotSaved (RecordKeysAbsent names))
            all (`mentions` notice) (hint : names) `shouldBe` True
    it "E-CRY-002 an absent key does not tell the user to restore a backup" $ do
        let
            notice = presentFailure Japanese plainLabels (NotSaved (KeyAbsent "store/a.owl"))
        all (`mentions` notice) ["store/a.owl", "E-CRY-002", "限りません"] `shouldBe` True
        mentions "restore" notice `shouldBe` False
