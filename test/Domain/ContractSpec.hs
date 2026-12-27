module Domain.ContractSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec hiding (after)

import Domain.Contract
import Domain.Contract.Schedule
import Domain.Shared.Money (RoundingMethod (..))
import Support.ContractContext (openContext)
import Support.Fixtures


cid :: Int -> ContractId
cid = mkId


ctx :: ContractContext
ctx = openContext


noCounterpartyCtx :: ContractContext
noCounterpartyCtx = openContext {counterpartyExists = const False}


noEvidenceCtx :: ContractContext
noEvidenceCtx = openContext {evidenceExists = const False}


rent :: ContractInput
rent =
    ContractInput {
        contractTitle = "事務所の賃貸借"
        , contractKind = LeaseContract
        , contractCounterparty = Just (mkId 100)
        , contractStartsOn = day 2026 4 1
        , contractEndsOn = Just (day 2028 3 31)
        , contractRenewal = AutoRenewal 24
        , contractNoticeDays = 90
        , contractPayment = Just (PaymentTerms (yen 120000) (BillingCycle 1) (day 2026 4 30))
        , contractNote = Nothing
        }


contractsFrom :: [ContractCommand] -> Either [ContractError] ContractState
contractsFrom = go emptyContracts
    where
        go state [] = Right state
        go state (c : cs) = decide ctx c state >>= \events -> go (foldl' applyEvent state events) cs


after :: [ContractCommand] -> ContractCommand -> Either [ContractError] [ContractEvent]
after setup command = contractsFrom setup >>= decide ctx command


registered :: Maybe Contract
registered = either (const Nothing) (findContract (cid 1)) (contractsFrom [RegisterContract (cid 1) rent])


spec :: Spec
spec = do
    describe "CT1 CT2 CT3 FR-CTR-001 RegisterContract" $ do
        it "登録した契約を保持する" $
            fmap contractContent registered `shouldBe` Just rent
        it "同じIDの二重登録を拒否する" $
            after [RegisterContract (cid 1) rent] (RegisterContract (cid 1) rent)
                `shouldRejectWith` DuplicateContractId (cid 1)
        it "空の題名を拒否する" $
            after [] (RegisterContract (cid 1) rent {contractTitle = "  "})
                `shouldRejectWith` BlankContractTitle
        it "終了日が開始日より前なら拒否する" $
            after [] (RegisterContract (cid 1) rent {contractEndsOn = Just (day 2026 3 31)})
                `shouldRejectWith` InvalidContractDates
        it "終了日=開始日は受け付ける（境界）" $
            shouldAccept (after [] (RegisterContract (cid 1) rent {contractEndsOn = Just (day 2026 4 1)}))
        it "負の申出期限日数を拒否する" $
            after [] (RegisterContract (cid 1) rent {contractNoticeDays = -1})
                `shouldRejectWith` InvalidNoticeDays
        it "申出期限0日は受け付ける（境界）" $
            shouldAccept (after [] (RegisterContract (cid 1) rent {contractNoticeDays = 0}))
        it "自動更新の月数が0以下なら拒否する" $
            after [] (RegisterContract (cid 1) rent {contractRenewal = AutoRenewal 0})
                `shouldRejectWith` InvalidRenewalMonths
        it "支払周期0を拒否する" $
            after
                []
                ( RegisterContract
                    (cid 1)
                    rent {contractPayment = Just (PaymentTerms (yen 100) (BillingCycle 0) (day 2026 4 30))}
                )
                `shouldRejectWith` InvalidPaymentTerms
        it "CT2 示さない周期は月払い、初回は開始日とし、示した値は直さずに検証へ渡す" $ do
            let
                payment = regularPayment (day 2026 4 1) (yen 100)
                registering terms = after [] (RegisterContract (cid 1) rent {contractPayment = Just terms})
            payment Nothing Nothing `shouldBe` PaymentTerms (yen 100) (BillingCycle 1) (day 2026 4 1)
            payment (Just 12) (Just (day 2026 5 31))
                `shouldBe` PaymentTerms (yen 100) (BillingCycle 12) (day 2026 5 31)
            shouldAccept (registering (payment Nothing Nothing))
            registering (payment (Just 0) Nothing) `shouldRejectWith` InvalidPaymentTerms
        it "支払額0を拒否する" $
            after
                []
                ( RegisterContract
                    (cid 1)
                    rent {contractPayment = Just (PaymentTerms (yen 0) (BillingCycle 1) (day 2026 4 30))}
                )
                `shouldRejectWith` InvalidPaymentTerms
        it "初回支払日が開始日より前なら拒否する" $
            after
                []
                ( RegisterContract
                    (cid 1)
                    rent {contractPayment = Just (PaymentTerms (yen 100) (BillingCycle 1) (day 2026 3 31))}
                )
                `shouldRejectWith` InvalidPaymentTerms
        it "存在しない取引先を拒否する" $ do
            let
                result = decide noCounterpartyCtx (RegisterContract (cid 1) rent) emptyContracts
            result `shouldRejectWith` ContractCounterpartyNotFound (mkId 100)
        it "取引先なしの契約は受け付ける" $
            shouldAccept (after [] (RegisterContract (cid 1) rent {contractCounterparty = Nothing}))
        it "複数の誤りをまとめて返す" $
            after [] (RegisterContract (cid 1) rent {contractTitle = "", contractNoticeDays = -1})
                `shouldBe` Left [BlankContractTitle, InvalidNoticeDays]
        it "CT2 負の支払額と負の自動更新月数を拒否する" $ do
            after
                []
                ( RegisterContract
                    (cid 1)
                    rent {contractPayment = Just (PaymentTerms (yen (-100)) (BillingCycle 1) (day 2026 4 30))}
                )
                `shouldRejectWith` InvalidPaymentTerms
            after [] (RegisterContract (cid 1) rent {contractRenewal = AutoRenewal (-12)})
                `shouldRejectWith` InvalidRenewalMonths
        it "CT2 支払額1円は受け付ける（境界・完全性）" $
            shouldAccept
                ( after
                    []
                    ( RegisterContract
                        (cid 1)
                        rent {contractPayment = Just (PaymentTerms (yen 1) (BillingCycle 1) (day 2026 4 30))}
                    )
                )
    describe "CT4 FR-CTR-002 ChangeContract / TerminateContract" $ do
        it "変更が反映される" $ do
            let
                changed = rent {contractTitle = "新事務所の賃貸借"}
                found =
                    findContract (cid 1)
                        <$> contractsFrom [RegisterContract (cid 1) rent, ChangeContract (cid 1) changed why]
            fmap (fmap contractContent) found `shouldBe` Right (Just changed)
        it "存在しない契約の変更を拒否する" $
            after [] (ChangeContract (cid 9) rent why) `shouldRejectWith` ContractNotFound (cid 9)
        it "解約後は有効でなくなる（解約日当日を含む）" $ do
            let
                found =
                    findContract (cid 1)
                        <$> contractsFrom
                            [RegisterContract (cid 1) rent, TerminateContract (cid 1) (day 2027 1 15) why]
            fmap (fmap (isActiveOn (day 2027 1 14))) found `shouldBe` Right (Just True)
            fmap (fmap (isActiveOn (day 2027 1 15))) found `shouldBe` Right (Just False)
        it "二重の解約を拒否する" $
            after
                [RegisterContract (cid 1) rent, TerminateContract (cid 1) (day 2027 1 15) why]
                (TerminateContract (cid 1) (day 2027 2 1) why)
                `shouldRejectWith` ContractAlreadyTerminated (cid 1)
        it "開始日より前の解約日を拒否する" $
            after [RegisterContract (cid 1) rent] (TerminateContract (cid 1) (day 2026 3 31) why)
                `shouldRejectWith` InvalidContractDates
        it "存在しない契約の解約を拒否する" $
            after [] (TerminateContract (cid 9) (day 2027 1 15) why)
                `shouldRejectWith` ContractNotFound (cid 9)
        it "不正な内容への変更を拒否し、元の契約を保持する" $ do
            after [RegisterContract (cid 1) rent] (ChangeContract (cid 1) rent {contractTitle = ""} why)
                `shouldRejectWith` BlankContractTitle
            fmap contractContent registered `shouldBe` Just rent
        it "変更と解約は理由付きイベントとして経緯が残る" $ do
            let
                changed = rent {contractTitle = "新事務所の賃貸借"}
            after
                [RegisterContract (cid 1) rent, ChangeContract (cid 1) changed why]
                (TerminateContract (cid 1) (day 2027 1 15) why)
                `shouldBe` Right [ContractTerminated (cid 1) (day 2027 1 15) why]
            contractsFrom [RegisterContract (cid 1) rent, ChangeContract (cid 1) changed why]
                `shouldSatisfy` either (const False) (\s -> fmap contractContent (findContract (cid 1) s) == Just changed)
    describe "FR-CTR-003 isActiveOn / noticeDeadline" $ do
        it "開始日前は有効でない、開始日当日は有効" $ do
            fmap (isActiveOn (day 2026 3 31)) registered `shouldBe` Just False
            fmap (isActiveOn (day 2026 4 1)) registered `shouldBe` Just True
        it "期間満了日当日は有効、翌日は有効でない" $ do
            fmap (isActiveOn (day 2028 3 31)) registered `shouldBe` Just True
            fmap (isActiveOn (day 2028 4 1)) registered `shouldBe` Just False
        it "申出期限は満了日の90日前" $
            fmap noticeDeadline registered `shouldBe` Just (Just (day 2028 1 1))
        it "期間の定めがなければ申出期限はない" $ do
            let
                found =
                    findContract (cid 1)
                        <$> contractsFrom [RegisterContract (cid 1) rent {contractEndsOn = Nothing}]
            fmap (fmap noticeDeadline) found `shouldBe` Right (Just Nothing)
    describe "FR-CTR-003 paymentDaysBetween" $ do
        it "月払いの支払予定日を生成する（月末の繰り上げなし）" $
            fmap (paymentDaysBetween (day 2026 4 1) (day 2026 7 31)) registered
                `shouldBe` Just [day 2026 4 30, day 2026 5 30, day 2026 6 30, day 2026 7 30]
        it "期間の境界を含む" $
            fmap (paymentDaysBetween (day 2026 4 30) (day 2026 4 30)) registered
                `shouldBe` Just [day 2026 4 30]
        it "契約終了日を過ぎた支払予定は含めない" $ do
            let
                days = paymentDaysBetween (day 2028 1 1) (day 2028 12 31) <$> registered
            days `shouldBe` Just [day 2028 1 30, day 2028 2 29, day 2028 3 30]
        it "支払条件がなければ空" $ do
            let
                found =
                    findContract (cid 1)
                        <$> contractsFrom [RegisterContract (cid 1) rent {contractPayment = Nothing}]
            fmap (fmap (paymentDaysBetween (day 2026 1 1) (day 2027 1 1))) found
                `shouldBe` Right (Just [])
    describe "CT5 FR-CTR-004 契約書の証憑の紐付け" $ do
        it "紐付けた証憑を保持し、理由付きイベントが残る" $ do
            after [RegisterContract (cid 1) rent] (LinkContractEvidence (cid 1) (mkId 200) why)
                `shouldBe` Right [ContractEvidenceLinked (cid 1) (mkId 200) why]
            let
                found =
                    findContract (cid 1)
                        <$> contractsFrom
                            [RegisterContract (cid 1) rent, LinkContractEvidence (cid 1) (mkId 200) why]
            fmap (fmap contractEvidence) found `shouldBe` Right (Just [mkId 200])
        it "複数の証憑を紐付けられる（完全性）" $ do
            let
                found =
                    findContract (cid 1)
                        <$> contractsFrom
                            [ RegisterContract (cid 1) rent
                            , LinkContractEvidence (cid 1) (mkId 200) why
                            , LinkContractEvidence (cid 1) (mkId 201) why
                            ]
            fmap (fmap contractEvidence) found `shouldBe` Right (Just [mkId 200, mkId 201])
        it "存在しない証憑を拒否する" $ do
            let
                state = either (const emptyContracts) id (contractsFrom [RegisterContract (cid 1) rent])
            decide noEvidenceCtx (LinkContractEvidence (cid 1) (mkId 200) why) state
                `shouldRejectWith` ContractEvidenceNotFound (mkId 200)
        it "存在しない契約への紐付けを拒否する" $
            after [] (LinkContractEvidence (cid 9) (mkId 200) why)
                `shouldRejectWith` ContractNotFound (cid 9)
        it "同じ証憑の二重の紐付けを拒否する" $
            after
                [RegisterContract (cid 1) rent, LinkContractEvidence (cid 1) (mkId 200) why]
                (LinkContractEvidence (cid 1) (mkId 200) why)
                `shouldRejectWith` ContractEvidenceAlreadyLinked (cid 1) (mkId 200)
        it "紐付けを外すと一覧から消え、経緯はイベントに残る" $ do
            after
                [RegisterContract (cid 1) rent, LinkContractEvidence (cid 1) (mkId 200) why]
                (UnlinkContractEvidence (cid 1) (mkId 200) why)
                `shouldBe` Right [ContractEvidenceUnlinked (cid 1) (mkId 200) why]
            let
                found =
                    findContract (cid 1)
                        <$> contractsFrom
                            [ RegisterContract (cid 1) rent
                            , LinkContractEvidence (cid 1) (mkId 200) why
                            , UnlinkContractEvidence (cid 1) (mkId 200) why
                            ]
            fmap (fmap contractEvidence) found `shouldBe` Right (Just [])
        it "紐付いていない証憑を外すことを拒否する" $
            after [RegisterContract (cid 1) rent] (UnlinkContractEvidence (cid 1) (mkId 200) why)
                `shouldRejectWith` ContractEvidenceNotLinked (cid 1) (mkId 200)
        it "契約の変更で証憑の紐付けは消えない" $ do
            let
                found =
                    findContract (cid 1)
                        <$> contractsFrom
                            [ RegisterContract (cid 1) rent
                            , LinkContractEvidence (cid 1) (mkId 200) why
                            , ChangeContract (cid 1) rent {contractTitle = "新事務所の賃貸借"} why
                            ]
            fmap (fmap contractEvidence) found `shouldBe` Right (Just [mkId 200])
        it "解約後も契約書の証憑を紐付けられる" $
            shouldAccept
                ( after
                    [RegisterContract (cid 1) rent, TerminateContract (cid 1) (day 2027 1 15) why]
                    (LinkContractEvidence (cid 1) (mkId 200) why)
                )
    describe "6.34 返済の条件の記録" $ do
        let
            loanContract = rent {contractKind = LoanContract, contractPayment = Nothing}
            terms =
                FinancingTerms {
                    side = Lent
                    , opening = AtInception (day 2027 1 31) (pos 1000000)
                    , rates = (day 2027 1 31, 365 / 10000) :| []
                    , repayment = LevelPrincipal (pos 250000)
                    , dueDates = DueDateRule (day 2027 2 28) EndOfMonth 1 4 KeepDueDate
                    , interest = InterestConvention (Daily Over365 ExcludeFirstDay CountToOriginalDate) InArrears Down
                    }
            lent = [RegisterContract (cid 1) loanContract, AgreeTerms (cid 1) terms]
            bothEnds = ChangeInterest (Daily OverActualYear IncludeBothDays CountToMovedDate) HalfUp
            linesOf commands =
                fmap
                    (>>= contractSchedule (const (Just True)))
                    (findContract (cid 1) <$> contractsFrom commands)
        it "FR-SCH-001 条件と利息の約束を契約の条件として記録し、予定表を導く" $ do
            fmap (fmap (fmap length)) (linesOf lent) `shouldBe` Right (Just (Right 4))
            fmap (fmap (fmap agreedTerms . contractTerms) . findContract (cid 1)) (contractsFrom lent)
                `shouldBe` Right (Just (Just terms))
            linesOf (take 1 lent) `shouldBe` Right Nothing
        it "FR-SCH-001 条件は一度だけ登録でき、定額の支払条件とは同時に持てない" $ do
            after lent (AgreeTerms (cid 1) terms) `shouldRejectWith` TermsAlreadyAgreed (cid 1)
            after [RegisterContract (cid 1) rent] (AgreeTerms (cid 1) terms)
                `shouldRejectWith` PaymentStatedTwice (cid 1)
            after lent (ChangeContract (cid 1) rent why) `shouldRejectWith` PaymentStatedTwice (cid 1)
            shouldAccept (after lent (ChangeContract (cid 1) loanContract why))
            after (take 1 lent <> [TerminateContract (cid 1) (day 2027 1 1) why]) (AgreeTerms (cid 1) terms)
                `shouldRejectWith` ContractAlreadyTerminated (cid 1)
            after [] (AgreeTerms (cid 1) terms) `shouldRejectWith` ContractNotFound (cid 1)
        it "PS4 予定表を計算できない条件・変更・繰上返済を記録しない" $ do
            after (take 1 lent) (AgreeTerms (cid 1) terms {repayment = LevelPayment (pos 1)})
                `shouldRejectWith` TermsRejected (PrincipalNotReduced (Installment 1))
            after lent (AmendTerms (cid 1) (day 2027 1 1) bothEnds why)
                `shouldRejectWith` TermsRejected (AmendmentBeforeOpening (day 2027 1 1))
            after
                lent
                (RecordPrepayment (cid 1) (day 2027 2 28) (Prepayment (pos 750001) KeepPayment PayOnNextDue) why)
                `shouldRejectWith` TermsRejected (PrepaymentExceedsPrincipal (day 2027 2 28) (yen 750000))
            after
                (lent <> [AmendTerms (cid 1) (day 2027 3 1) bothEnds why])
                (AmendTerms (cid 1) (day 2027 3 1) bothEnds why)
                `shouldRejectWith` TermsRejected (AmendmentRepeated (day 2027 3 1))
            after (take 1 lent) (AmendTerms (cid 1) (day 2027 3 1) bothEnds why)
                `shouldRejectWith` TermsNotAgreed (cid 1)
        it "FR-SCH-005 変更と繰上返済を、適用開始日と理由とともに順に残し、過去の回を変えない" $ do
            let
                amended =
                    lent
                        <> [ AmendTerms (cid 1) (day 2027 3 1) bothEnds why
                           , RecordPrepayment (cid 1) (day 2027 3 31) (Prepayment (pos 100000) KeepPayment PayWithPrepayment) why
                           ]
            fmap (fmap (fmap agreedAmendments . contractTerms) . findContract (cid 1)) (contractsFrom amended)
                `shouldBe` Right
                    ( Just
                        ( Just
                            [ RecordedAmendment (TermsAmended (day 2027 3 1) bothEnds) why
                            , RecordedAmendment
                                (PrincipalPrepaid (day 2027 3 31) (Prepayment (pos 100000) KeepPayment PayWithPrepayment))
                                why
                            ]
                        )
                    )
            fmap (fmap (fmap (take 1))) (linesOf amended) `shouldBe` fmap (fmap (fmap (take 1))) (linesOf lent)
            linesOf amended `shouldNotBe` linesOf lent
        it "DEC-045 利息の約束は、同じ取引先の契約からだけ、今の約束を写せる" $ do
            let
                other counterparty = loanContract {contractCounterparty = counterparty}
                copyTo counterparty =
                    either (const Nothing) Just $
                        copyInterestConvention (cid 1) (cid 2)
                            <$> contractsFrom
                                ( lent
                                    <> [AmendTerms (cid 1) (day 2027 3 1) bothEnds why, RegisterContract (cid 2) (other counterparty)]
                                )
            copyTo (Just (mkId 100))
                `shouldBe` Just
                    (Right (InterestConvention (Daily OverActualYear IncludeBothDays CountToMovedDate) InArrears HalfUp))
            copyTo (Just (mkId 101)) `shouldBe` Just (Left (ConventionFromAnotherCounterparty (cid 1)))
            copyTo Nothing `shouldBe` Just (Left (ConventionFromAnotherCounterparty (cid 1)))
            fmap
                (copyInterestConvention (cid 2) (cid 1))
                (contractsFrom (lent <> [RegisterContract (cid 2) loanContract]))
                `shouldBe` Right (Left (TermsNotAgreed (cid 2)))
