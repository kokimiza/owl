-- | 届いた取引先・拠点・仕訳辞書の記録（eyrie の設計書 8.4「取引先・拠点・部門の変更と記帳」）。
module Domain.Book.Step.MasterSpec (spec) where

import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Domain.Book
import Domain.Book.Account (AccountCommand (..), Side (..), SubaccountRequirement (..))
import Domain.Book.Step
import Domain.Event
import Domain.Ledger.Journal (DraftInput (..), LineInput (..))
import Domain.Management.Tags (LineTags (..), emptyLineTags)
import Domain.Master.Counterparty
    ( CounterpartyCommand (..)
    , CounterpartyEvent (..)
    , CounterpartyInput (..)
    )
import Domain.Master.JournalTemplate
    ( JournalTemplateCommand (..)
    , JournalTemplateInput (..)
    , TemplateLine (..)
    )
import Domain.Master.Office
    ( Office (..)
    , OfficeAddress (..)
    , OfficeCommand (..)
    , OfficeEvent (..)
    , OfficeInput (..)
    )
import Support.AppFixtures (bookCreated)
import Support.Fixtures
import Support.Stepping

import Domain.Master.JournalTemplate qualified as JournalTemplate
import Domain.Master.Office qualified as Office


spec :: Spec
spec = describe "step for counterparties, offices and templates" $ do
    created <- runIO bookCreated
    let
        start = nothingJudged {judgedBook = created}
        cash = accountOf created "1111"
        fees = accountOf created "5111"
        party = mkId 801
        branch = mkId 802
        depot = mkId 803
        template = mkId 804
        content name = supplierInput {counterpartyName = name}
        site name = OfficeInput name (OfficeAddress Nothing ("大阪市" :| [])) (day 2027 1 1)
        line account side = TemplateLine account Nothing (Just party) side Nothing
        monthly name = JournalTemplateInput name [] "毎月の費用" (line fees Debit :| [line cash Credit])
        setting =
            [WriteCounterparty (RegisterCounterparty party (content "機材商事"))]
                <> map WriteOffice [RegisterOffice branch (site "大阪"), RegisterOffice depot (site "倉庫")]
                <> [WriteJournalTemplate (RegisterJournalTemplate template (monthly "通信費"))]
    base <- runIO (expectRight "the masters" (put start (1, [], decided start setting)))
    let
        on = decided base
        beside x y = outcomeIn [1] base (on x) (on y)
        parties = map WriteCounterparty
        sites = map WriteOffice
        templates = map WriteJournalTemplate
        main' = maybe (mkId 1) officeId (Office.findPrimaryOffice (bookOffices created))
        tagged input tags = input {diLines = [l {liTags = tags, liCounterparty = Just party} | l <- diLines input]}
        plain = entryOf (day 2027 3 1) fees cash 500

    describe "counterparties" $ do
        it "takes the same stop or return once, and asks about every change, whose names are erasable" $ do
            let
                rename name r = parties [ChangeCounterparty party (content name) (reason r)]
                stop r = parties [DeactivateCounterparty party (reason r)]
            beside (rename "甲" "改名") (rename "甲" "改名") `shouldBe` Right Chosen
            beside (rename "甲" "改名") (rename "乙" "改名") `shouldBe` Right Chosen
            beside (rename "甲" "改名") (rename "甲" "誤字") `shouldBe` Right Chosen
            beside (stop "廃業") (stop "廃業") `shouldBe` Right Together
            beside (stop "廃業") (stop "重複") `shouldBe` Right Chosen
            beside (stop "廃業") (rename "甲" "改名") `shouldBe` Right Chosen
            stopped <- expectRight "a stop" (put base (2, [1], on (stop "廃業")))
            let
                again r = decided stopped (parties [ReactivateCounterparty party (reason r)])
            outcomeIn [1, 2] stopped (again "再開") (again "再開") `shouldBe` Right Together
            outcomeIn [1, 2] stopped (again "再開") (again "誤り") `shouldBe` Right Chosen
        it "takes a stop or a change beside an entry with the counterparty" $
            for_
                [ DeactivateCounterparty party why
                , ChangeCounterparty party (content "甲") why
                ]
                \change ->
                    beside (parties [change]) (posted (mkId 70) (tagged plain emptyLineTags)) `shouldBe` Right Together
        it "takes two registrations alike, and refuses a second one of the same identity" $ do
            let
                register i name = parties [RegisterCounterparty i (content name)]
            beside (register (mkId 811) "甲") (register (mkId 812) "甲") `shouldBe` Right Together
            beside (register (mkId 811) "甲") (register (mkId 811) "乙") `shouldBe` Right Chosen
        it "refuses a change that OWL would not record" $
            put base (2, [1], [CounterpartyEvent (CounterpartyChanged party (content " ") why)])
                `shouldSatisfy` notAllowed

    describe "offices" $ do
        let
            close i date r = sites [CloseOffice i date Nothing (reason r)]
            primary i r = sites [SetPrimaryOffice i (reason r)]
        it "takes the same closing once, and asks when the day or the reason differs" $ do
            beside (close branch (day 2027 3 31) "移転") (close branch (day 2027 3 31) "移転")
                `shouldBe` Right Together
            beside (close branch (day 2027 3 31) "移転") (close branch (day 2027 4 1) "移転")
                `shouldBe` Right Chosen
            beside (close branch (day 2027 3 31) "移転") (close branch (day 2027 3 31) "閉店")
                `shouldBe` Right Chosen
            beside (close branch (day 2027 3 31) "移転") (sites [ChangeOffice branch (site "京都") why])
                `shouldBe` Right Chosen
            beside (close branch (day 2027 3 31) "移転") (close depot (day 2027 3 31) "移転")
                `shouldBe` Right Together
        it "takes a closing beside an entry dated after it" $
            beside
                (close branch (day 2027 1 31) "移転")
                (posted (mkId 70) (tagged plain emptyLineTags {tagOffice = Just branch}))
                `shouldBe` Right Together
        it "asks which office becomes the primary one, and when it is closed beside" $ do
            beside (primary branch "移転") (primary branch "移転") `shouldBe` Right Together
            beside (primary branch "移転") (primary depot "移転") `shouldBe` Right Chosen
            beside (primary branch "移転") (close branch (day 2027 3 31) "移転") `shouldBe` Right Chosen
            beside (primary branch "移転") (close depot (day 2027 3 31) "移転") `shouldBe` Right Together
        it
            "takes the closing of the primary office with its successor, also beside the same change of the primary"
            $ do
                let
                    move successor = sites [CloseOffice main' (day 2027 3 31) (Just successor) (reason "移転")]
                length (on (move branch)) `shouldBe` 2
                beside (move branch) (move branch) `shouldBe` Right Together
                beside (move branch) (move depot) `shouldBe` Right Chosen
                beside (move branch) (primary branch "移転") `shouldBe` Right Together
        it "refuses to close the primary office without a successor, or to hide the former one" $ do
            put base (2, [1], [OfficeEvent (OfficeClosed main' (day 2027 3 31) why)]) `shouldSatisfy` notAllowed
            put base (2, [1], [OfficeEvent (PrimaryOfficeChanged depot branch why)])
                `shouldSatisfy` refusedOtherwise
            put base (2, [1], [OfficeEvent (OfficeRegistered (mkId 805) (site "支店") True)])
                `shouldSatisfy` refusedOtherwise

    describe "templates" $ do
        let
            change name = templates [ChangeJournalTemplate template (monthly name) why]
        it "takes the same change or stop once, and asks when they differ" $ do
            let
                stop r = templates [DeactivateJournalTemplate template (reason r)]
            beside (change "甲") (change "甲") `shouldBe` Right Together
            beside (change "甲") (change "乙") `shouldBe` Right Chosen
            beside (stop "不要") (stop "不要") `shouldBe` Right Together
            beside (stop "不要") (stop "重複") `shouldBe` Right Chosen
            beside (stop "不要") (change "甲") `shouldBe` Right Chosen
            stopped <- expectRight "a stop" (put base (2, [1], on (stop "不要")))
            let
                again r = decided stopped (templates [ReactivateJournalTemplate template (reason r)])
            outcomeIn [1, 2] stopped (again "再開") (again "再開") `shouldBe` Right Together
            outcomeIn [1, 2] stopped (again "再開") (again "誤り") `shouldBe` Right Chosen
        it "takes a change or a stop beside a draft made from the template" $ do
            let
                drafting =
                    [ExpandJournalTemplate (mkId 70) template (day 2027 3 1) Nothing [(1, pos 5), (2, pos 5)] why]
            beside (change "甲") drafting `shouldBe` Right Together
            beside (templates [DeactivateJournalTemplate template why]) drafting `shouldBe` Right Together
        it "takes a template beside a stop of what its lines point to, and refuses one that points nowhere" $ do
            let
                registering = templates [RegisterJournalTemplate (mkId 806) (monthly "別")]
                part = mkId 807
                withPart = on [WriteAccount (AddSubaccount fees part "01" "携帯")]
                partial =
                    (monthly "別") {jtLines = TemplateLine fees (Just part) Nothing Debit Nothing :| [line cash Credit]}
            for_
                [ [WriteAccount (DeactivateAccount fees why)]
                ,
                    [ WriteAccount (AddSubaccount fees part "01" "携帯")
                    , WriteAccount (SetSubaccountRequirement fees Required why)
                    ]
                , [WriteCounterparty (DeactivateCounterparty party why)]
                ]
                \stop -> beside registering stop `shouldBe` Right Together
            parted <- expectRight "a subaccount" (put base (2, [1], withPart))
            outcomeIn
                [1, 2]
                parted
                (decided parted (templates [RegisterJournalTemplate (mkId 806) partial]))
                (decided parted [WriteAccount (DeactivateSubaccount fees part why)])
                `shouldBe` Right Together
            let
                pointing i = (monthly "別") {jtLines = TemplateLine fees Nothing (Just i) Debit Nothing :| [line cash Credit]}
                registered i = [JournalTemplateEvent (JournalTemplate.JournalTemplateRegistered (mkId 806) (pointing i))]
            put base (2, [1], registered party) `shouldSatisfy` taken
            put base (2, [1], registered (mkId 899)) `shouldSatisfy` notAllowed
