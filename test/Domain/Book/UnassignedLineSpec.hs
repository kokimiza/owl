-- | 必須にした補助科目・分析軸の指定がない、確定済みの明細の点検（設計書 7 章 CHK-MST-04）。
module Domain.Book.UnassignedLineSpec (spec) where

import Data.Foldable (traverse_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (Day)
import Test.Hspec

import Domain.Book
import Domain.Management.Tags (Axis (..), AxisRequirement (..), LineTags (..), emptyLineTags)
import Domain.Shared.Check
import Domain.Shared.DateRange (mkDateRange)
import Domain.Shared.Money (Currency (JPY))
import Domain.Shared.Ref (EntityRef (..))
import Support.AppFixtures (dummyFounder)
import Support.Fixtures
import Support.LedgerFixtures (draft, eid, line)

import Domain.Book.Account qualified as A
import Domain.Event qualified as E
import Domain.Ledger.Journal qualified as J
import Domain.Master.Office qualified as O


headOffice :: O.OfficeId
headOffice = mkId 900


mizuho :: A.SubaccountId
mizuho = mkId 951


begin :: BookCommand
begin =
    CreateBook
        (mkId 1000)
        (BookInput "OWL帳簿" (Entity "事業主" SoleProprietor) JPY "Asia/Tokyo")
        headOffice
        (O.OfficeInput "本店" (O.OfficeAddress Nothing ("東京都千代田区千代田1-1" :| [])) (day 2027 1 1))
        (day 2027 1 1)
        (day 2027 12 31)
        (map mkId [1000 ..])
        (mkId 800)
        dummyFounder


-- | 科目表の ID が要るので、作ったばかりの帳簿からコマンドを組み立てる。
recorded :: ((A.AccountCode -> A.AccountId) -> [BookCommand]) -> IO BookState
recorded commands = do
    created <- run emptyBookState begin
    let
        accountOf code = maybe (mkId 0) A.accountId (A.findAccountByCode code (bookChart created))
    foldl' (\state command -> state >>= (`run` command)) (pure created) (commands accountOf)
    where
        run state command = foldl' applyEvent state <$> expectRight (show command) (decide command state)


-- | 普通預金の売上を確定する。預金の明細は1行目。
sale
    :: Int -> Day -> (J.LineInput -> J.LineInput) -> (A.AccountCode -> A.AccountId) -> [BookCommand]
sale n on change accountOf =
    [ WriteJournal
        ( J.CreateDraft
            (eid n)
            (draft on "売上" [change (line (accountOf "1012") A.Debit 1000), line (accountOf "4001") A.Credit 1000])
        )
    , WriteJournal (J.Post (eid n) [])
    ]


bankSubaccount
    , subaccountRequired
    , subaccountOptional
    , officeRequired
        :: (A.AccountCode -> A.AccountId) -> [BookCommand]
bankSubaccount accountOf = [WriteAccount (A.AddSubaccount (accountOf "1012") mizuho "01" "みずほ銀行")]
subaccountRequired accountOf = [WriteAccount (A.SetSubaccountRequirement (accountOf "1012") A.Required why)]
subaccountOptional accountOf = [WriteAccount (A.SetSubaccountRequirement (accountOf "1012") A.Optional why)]
officeRequired accountOf = [WriteAccount (A.SetAxisRequirement (accountOf "1012") OfficeAxis AxisRequired why)]


atMizuho, atHeadOffice :: J.LineInput -> J.LineInput
atMizuho l = l {J.liSubaccount = Just mizuho}
atHeadOffice l = l {J.liTags = emptyLineTags {tagOffice = Just headOffice}}


inJanuary :: Day
inJanuary = day 2027 1 10


-- | 点検の結果と、該当した明細。
listed :: BookState -> [(CheckStatus, [Finding])]
listed state =
    [ (checkStatus c, checkFindings c) | c <- checkBook emptyCheckInputs state, checkId c == "CHK-MST-04"
    ]


bankLineOf :: Int -> BookState -> Finding
bankLineOf n state =
    Finding
        [ RefLine (J.LineId (eid n) 1)
        , RefAccount (maybe (mkId 0) A.accountId (A.findAccountByCode "1012" (bookChart state)))
        ]


spec :: Spec
spec = describe "CHK-MST-04 J13 MG2 必須にした科目に残る、指定のない明細" $ do
    it "lists a line posted before its subaccount became required, for information only" $ do
        state <- recorded (bankSubaccount <> sale 1 inJanuary id <> subaccountRequired)
        listed state `shouldBe` [(Info, [bankLineOf 1 state])]
        requiresAcknowledgement Info `shouldBe` False
    it "lists a line posted before an axis became required" $ do
        state <- recorded (sale 1 inJanuary id <> officeRequired)
        listed state `shouldBe` [(Info, [bankLineOf 1 state])]
    it "lists a line once when both are missing" $ do
        state <- recorded (bankSubaccount <> sale 1 inJanuary id <> subaccountRequired <> officeRequired)
        listed state `shouldBe` [(Info, [bankLineOf 1 state])]
    it "passes when every line names what is required" $ do
        state <-
            recorded
                (bankSubaccount <> sale 1 inJanuary (atMizuho . atHeadOffice) <> subaccountRequired <> officeRequired)
        listed state `shouldBe` [(Passed, [])]
    it "lists only the lines without one" $ do
        state <-
            recorded
                (bankSubaccount <> sale 1 inJanuary atMizuho <> sale 2 (day 2027 1 11) id <> subaccountRequired)
        listed state `shouldBe` [(Info, [bankLineOf 2 state])]
    it "does not apply while nothing is required, or once it is no longer required" $ do
        never <- recorded (bankSubaccount <> sale 1 inJanuary id)
        listed never `shouldBe` [(NotApplicable, [])]
        lifted <-
            recorded (bankSubaccount <> sale 1 inJanuary id <> subaccountRequired <> subaccountOptional)
        listed lifted `shouldBe` [(NotApplicable, [])]
    it "leaves out a draft, which is refused when it is posted" $ do
        state <-
            recorded
                ( \accountOf ->
                    bankSubaccount accountOf <> take 1 (sale 1 inJanuary id accountOf) <> subaccountRequired accountOf
                )
        listed state `shouldBe` [(Passed, [])]
        J.entryStatus <$> J.findEntry (eid 1) (bookLedger state) `shouldBe` Just J.Draft
    it "disappears once the entry is reversed and recorded again with the subaccount" $ do
        let
            again = const [WriteJournal (J.Reverse (eid 1) (eid 2) inJanuary why)] <> sale 3 inJanuary atMizuho
        state <- recorded (bankSubaccount <> sale 1 inJanuary id <> subaccountRequired <> again)
        listed state `shouldBe` [(Passed, [])]
        J.reversedBy <$> J.findEntry (eid 1) (bookLedger state) `shouldBe` Just (Just (eid 2))
    it "points to the original, not to the entry that takes it back at the start of the next period" $ do
        state <- recorded (bankSubaccount <> sale 1 inJanuary id <> subaccountRequired)
        original <- expectJust "original" (J.findEntry (eid 1) (bookLedger state))
        let
            lines' = [line (J.lineAccount l) (J.lineSide l) 1000 | l <- J.journalLines original]
        takingBack <-
            expectRight
                "entry"
                ( J.createDraftEntry
                    (eid 2)
                    (draft (day 2027 2 1) "取崩し" lines') {J.diOrigin = J.ScheduledReversalOf (eid 1)}
                )
        let
            after' =
                foldl' applyEvent state (map E.JournalEvent [J.JournalDrafted takingBack, J.JournalPosted (eid 2)])
        listed after' `shouldBe` [(Info, [bankLineOf 1 state])]
    describe "期間の境界" $
        traverse_
            ( \(on, found) -> it ("a line dated " <> show on <> if found then " is listed" else " is not listed") $ do
                state <- recorded (bankSubaccount <> sale 1 on id <> subaccountRequired)
                range <- expectJust "range" (mkDateRange (day 2027 2 1) (day 2027 2 28))
                [checkFindings c | c <- readiness emptyCheckInputs range state, checkId c == "CHK-MST-04"]
                    `shouldBe` [[bankLineOf 1 state | found]]
            )
            [(day 2027 1 31, False), (day 2027 2 1, True), (day 2027 2 28, True), (day 2027 3 1, False)]
