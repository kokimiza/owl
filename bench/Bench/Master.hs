{-# LANGUAGE RecordWildCards #-}

-- | マスタ・契約・期限・法令の規則のベンチ。
module Bench.Master (masterBenchmarks) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.UUID.Types (fromWords)
import Test.Tasty.Bench

import Data.Text qualified as T

import Bench.Material
import Domain.Book
    ( BookState
    , TxHeader (..)
    , bookChart
    , bookCounterparties
    , checkBook
    , emptyBookState
    , emptyCheckInputs
    )
import Domain.Book.Account (Side (..))
import Domain.Book.Transaction (TxLink (..))
import Domain.Event (DomainEvent (..))
import Domain.LegalRule
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Id (Id (..))
import Domain.Shared.Money (Currency (JPY), Money (..), Positive, RoundingMethod (Down), mkPositive)
import Domain.Shared.Occasion (Occasion (..))
import Domain.Shared.Reason (mkReason)
import Domain.Taxpayer (PeriodProfile)
import Interface.View.Notice (wrapLine)
import Query.MasterView (suggestJournalTemplates)
import Support.History
import Support.TaxpayerFixtures (individualProfile)

import Domain.Book.State qualified as BookState
import Domain.Contract qualified as Contract
import Domain.Contract.Schedule qualified as Schedule
import Domain.Deadline qualified as Deadline
import Domain.Master.JournalTemplate qualified as JournalTemplate
import Domain.Master.Office qualified as Office
import Query.ScheduleView qualified as ScheduleView


masterBenchmarks :: Material -> [Benchmark]
masterBenchmarks Material {..} =
    [ bgroup
        "master"
        [ bench
            "close the primary office among 200"
            ( whnf
                ( either (const ()) deepForce
                    . Office.decide
                        ( Office.CloseOffice
                            (officeIdOf 1)
                            (fromGregorian 2027 6 30)
                            (Just (officeIdOf 2))
                            (fromMaybe (error "reason") (either (const Nothing) Just (mkReason "移転")))
                        )
                )
                (offices 200)
            )
        , bench "check 200 offices" (whnf (length . Office.validateOffices) (offices 200))
        , bench
            "suggest journal templates among 500"
            ( whnf
                (length . suggestJournalTemplates "term-49" (bookChart (historyState rich)))
                (templates rich 500)
            )
        , bench
            "expand a journal template into a draft"
            ( whnf
                ( \state -> case JournalTemplate.findAllJournalTemplates state of
                    template : _ ->
                        either
                            (const 0)
                            (length . show)
                            ( JournalTemplate.expandTemplate
                                ( JournalTemplate.JournalTemplateContext
                                    (bookChart (historyState rich))
                                    (bookCounterparties (historyState rich))
                                    Recording
                                )
                                (fromGregorian 2027 4 5)
                                Nothing
                                [(1, amount), (2, amount)]
                                (fromMaybe (error "reason") (either (const Nothing) Just (mkReason "辞書から")))
                                template
                            )
                    [] -> 0
                )
                (templates rich 1)
            )
        , bench
            "check the book (300 transactions)"
            (whnf (length . show . checkBook emptyCheckInputs) (historyState many))
        ]
    , bgroup
        "legal rule"
        [ bench
            "select from 1000 rules"
            ( whnf
                ( \set ->
                    deepForce
                        [ selectRule set (ruleIdOf i) (Subject Nothing Nothing Nothing Nothing) (fromGregorian 2027 10 1)
                        | i <- [1 .. 1000]
                        ]
                )
                (rules 500)
            )
        , bench
            "adopt 500 known rules onto 20 sets"
            ( whnf
                (either (const ()) deepForce . decide (AdoptRuleSet (rulesIn "again" [1 .. 500])))
                adoptedTwenty
            )
        , bench
            "check a set of 1000 rules"
            ( whnf
                ( either (const ()) deepForce
                    . mkRuleSet (fromMaybe (error "v") (mkRuleSetVersion "b"))
                    . ruleSetRules
                )
                (rules 500)
            )
        ]
    , bgroup
        "contract and deadline"
        [ bench
            "derive deadlines from 200 contracts (3 years)"
            ( whnf
                ( length
                    . Deadline.deriveContractDeadlines
                        (fromGregorian 2026 1 1)
                        (fromGregorian 2028 12 31)
                )
                (contracts 200)
            )
        , bench
            "loan schedules (200 loans of 360 payments, one change each)"
            (whnf (sum . map (either length length . ScheduleView.viewLines) . uncurry loanSchedules) (loans 200))
        , bench
            "derive tax deadlines with holiday deferral (10 rules, 20 periods)"
            ( whnf
                ( length
                    . Deadline.deriveTaxDeadlines
                        (fromGregorian 2024 1 1)
                        (fromGregorian 2045 12 31)
                        taxDeadlineRules
                )
                taxProfiles
            )
        , bench
            "wrap a long notice at 80 columns"
            (whnf (sum . map T.length . wrapLine 80) (T.replicate 200 "会計処理の選択肢、"))
        ]
    ]


-- | 50 件ずつの組を 20 回採用した状態（版は合わせて 2000）。
adoptedTwenty :: LegalRuleState
adoptedTwenty =
    foldl'
        applyEvent
        emptyLegalRuleState
        [ RuleSetAdopted (rulesIn (T.pack ("set-" <> show k)) [k * 50 + 1 .. k * 50 + 50])
        | k <- [0 .. 19 :: Int]
        ]


-- | 事業所を @n@ 件登録した状態（最初の事業所が主たる事業所）。
offices :: Int -> Office.OfficeState
offices n =
    foldl'
        Office.applyEvent
        Office.emptyOffices
        [ Office.OfficeRegistered (officeIdOf i) officeInput (i == 1)
        | i <- [1 .. n]
        ]


officeIdOf :: Int -> Office.OfficeId
officeIdOf i = Id (fromWords 0 0 1 (fromIntegral i))


amount :: Positive
amount = fromMaybe (error "amount") (either (const Nothing) Just (mkPositive (Money JPY 3000)))


-- | 仕訳辞書を @n@ 件登録した状態（消耗品費／普通預金、金額は記帳時）。
templates :: History -> Int -> JournalTemplate.JournalTemplateState
templates h n =
    foldl'
        JournalTemplate.applyEvent
        JournalTemplate.emptyJournalTemplates
        [ JournalTemplate.JournalTemplateRegistered
            (Id (fromWords 0 0 2 (fromIntegral i)))
            ( JournalTemplate.JournalTemplateInput
                (T.pack ("template-" <> show i))
                [T.pack ("term-" <> show i)]
                "消耗品の購入"
                ( JournalTemplate.TemplateLine (accountIdOf "5110" h) Nothing Nothing Debit Nothing
                    :| [JournalTemplate.TemplateLine (accountIdOf "1012" h) Nothing Nothing Credit Nothing]
                )
            )
        | i <- [1 .. n]
        ]


officeInput :: Office.OfficeInput
officeInput = Office.OfficeInput "本店" (Office.OfficeAddress Nothing ("東京都" :| [])) (fromGregorian 2027 1 1)


-- | 月払いの契約 n 件（期限の導出の計測用）。
contracts :: Int -> [Contract.Contract]
contracts n =
    Contract.findAllContracts $
        foldl'
            Contract.applyEvent
            Contract.emptyContracts
            [ Contract.ContractRegistered
                (Id (fromWords 7 7 7 (fromIntegral i)))
                Contract.ContractInput {
                    Contract.contractTitle = "契約" <> T.show i
                    , Contract.contractKind = Contract.LeaseContract
                    , Contract.contractCounterparty = Nothing
                    , Contract.contractStartsOn = fromGregorian 2026 4 1
                    , Contract.contractEndsOn = Just (fromGregorian 2028 3 31)
                    , Contract.contractRenewal = Contract.AutoRenewal 24
                    , Contract.contractNoticeDays = 90
                    , Contract.contractPayment =
                        Just
                            ( Contract.PaymentTerms
                                (Money JPY 120000)
                                (Contract.BillingCycle 1)
                                (fromGregorian 2026 4 30)
                            )
                    , Contract.contractNote = Nothing
                    }
            | i <- [1 .. n]
            ]


loanSchedules :: [(TxHeader, [DomainEvent])] -> BookState -> [ScheduleView.ScheduleView]
loanSchedules = ScheduleView.scheduleViews (fromGregorian 2030 1 1) Nothing


-- | 30 年・毎月払いの貸付 n 件。途中で一度だけ利率を変える。
loans :: Int -> ([(TxHeader, [DomainEvent])], BookState)
loans n = (history, foldl' BookState.applyEvent emptyBookState (concatMap snd history))
    where
        history = [(header i, recorded i) | i <- [1 .. n]]
        header i =
            TxHeader
                (Id (uuidOf 0))
                (Id (uuidOf i))
                (if i == 1 then Genesis else Follows (Id (uuidOf (i - 1))))
                (declaredUser "owner")
                (UTCTime (fromGregorian 2027 1 1) 0)
        yenOf = fromMaybe amount . either (const Nothing) Just . mkPositive . Money JPY
        recorded i =
            let
                contract = Id (fromWords 7 7 7 (fromIntegral i))
            in
                map ContractEvent $
                    [ Contract.ContractRegistered
                        contract
                        Contract.ContractInput {
                            Contract.contractTitle = "貸付" <> T.show i
                            , Contract.contractKind = Contract.LoanContract
                            , Contract.contractCounterparty = Nothing
                            , Contract.contractStartsOn = fromGregorian 2026 1 31
                            , Contract.contractEndsOn = Nothing
                            , Contract.contractRenewal = Contract.NoRenewal
                            , Contract.contractNoticeDays = 0
                            , Contract.contractPayment = Nothing
                            , Contract.contractNote = Nothing
                            }
                    , Contract.ContractTermsAgreed contract terms
                    ]
                        <> [ Contract.ContractTermsAmended
                                contract
                                (fromGregorian 2031 1 31)
                                (Schedule.ChangeRate (1 / 40))
                                reason
                           | Right reason <- [mkReason "見直し"]
                           ]
        terms =
            Schedule.FinancingTerms {
                Schedule.side = Schedule.Lent
                , Schedule.opening = Schedule.AtInception (fromGregorian 2026 1 31) (yenOf 36000000)
                , Schedule.rates = (fromGregorian 2026 1 31, 3 / 100) :| []
                , Schedule.repayment = Schedule.LevelPrincipal (yenOf 100000)
                , Schedule.dueDates =
                    Schedule.DueDateRule (fromGregorian 2026 2 28) Schedule.EndOfMonth 1 360 Schedule.NextBusinessDay
                , Schedule.interest =
                    Schedule.InterestConvention
                        (Schedule.Daily Schedule.OverActualYear Schedule.ExcludeFirstDay Schedule.CountToMovedDate)
                        Schedule.InArrears
                        Down
                }


-- | 同梱の期限規則と同じ形の規則（ベンチ用）。
taxDeadlineRules :: [Deadline.DeadlineRule]
taxDeadlineRules =
    [ Deadline.DeadlineRule {
        Deadline.ruleKey = "bench." <> T.show i
        , Deadline.ruleTitle = "申告"
        , Deadline.ruleCategory = Deadline.TaxFiling
        , Deadline.ruleTaxpayers = []
        , Deadline.ruleConsumptionTax = Nothing
        , Deadline.ruleOffset = Deadline.FixedDayAfterPeriodEnd 3 15
        , Deadline.ruleUseFilingExtension = False
        , Deadline.ruleDeferOnHoliday = True
        , Deadline.ruleNote = Nothing
        , Deadline.ruleBasis = Nothing
        , Deadline.ruleVersionNumber = Just 1
        , Deadline.ruleReview = Nothing
        }
    | i <- [1 .. 10 :: Int]
    ]


taxProfiles :: [PeriodProfile]
taxProfiles =
    [maybe (error "profile") id (individualProfile y) | y <- [2024 .. 2043]]
