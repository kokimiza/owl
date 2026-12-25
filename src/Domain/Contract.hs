{- | 契約台帳（設計書 6.26, FR-CTR-*）。

家賃・サブスクリプション・保険・借入・リースなど、期間を持ち更新や解約の
期限がある契約そのものを記録する。定期取引（6.24.3、支払いの発生）とは別の
概念で、こちらは「何を・誰と・いつまで・どう更新するか」を持つ。
個人事業者でも法人でも同じ形で使える（事業者の種類に依存しない）。

'Contract' と 'ContractState' の構成子は公開しない。状態を変えられるのは
'decide' が検証して返した 'ContractEvent' を 'applyEvent' することだけである。
-}
module Domain.Contract
    ( ContractId
    , ContractKind (..)
    , BillingCycle (..)
    , cycleMonths
    , PaymentTerms (..)
    , RenewalTerms (..)
    , ContractInput (..)
    , Contract
    , contractId
    , contractContent
    , contractEvidence
    , terminatedOn
    , contractTerms
    , contractSettlements
    , contractApportionments
    , nextApportionmentNumber
    , AgreedTerms (..)
    , RecordedAmendment (..)
    , contractSchedule
    , agreedSchedule
    , paymentsAwaitingSchedule
    , nextScheduleNumber
    , copyInterestConvention
    , isActiveOn
    , noticeDeadline
    , paymentDaysBetween
    , ContractState
    , emptyContracts
    , findContract
    , findAllContracts
    , ContractContext (..)
    , BasisInput (..)
    , effectiveSettlements
    , ContractCommand (..)
    , ContractEvent (..)
    , ContractError (..)
    , decide
    , applyEvent
    )
where

import Control.Monad (when)
import Data.Bifunctor (first)
import Data.Data (Data)
import Data.Foldable (find, traverse_)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day, addDays, addGregorianMonthsClip)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Contract.Apportionment
import Domain.Contract.CounterpartySchedule
import Domain.Contract.Schedule
import Domain.Contract.Settlement
import Domain.Evidence (EvidenceId)
import Domain.LegalRule.Ref (LegalRuleRef)
import Domain.Master.Counterparty (CounterpartyId)
import Domain.Shared.DateRange (rangeStart)
import Domain.Shared.Id
import Domain.Shared.Money (Money (..))
import Domain.Shared.Reason (Reason)
import Domain.Shared.Validation (Validation, check, ok, toEither)


type ContractId = Id 'KContract


-- | 契約の種類。表示と集計のための区分で、会計処理は決めない。
data ContractKind
    = LeaseContract
    | SubscriptionContract
    | InsuranceContract
    | LoanContract
    | ServiceContract
    | OtherContract
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


-- | 支払周期。月数で表す（月払い=1、年払い=12）。
newtype BillingCycle = BillingCycle Int
    deriving stock (Data, Eq, Generic, Ord, Show)


cycleMonths :: BillingCycle -> Int
cycleMonths (BillingCycle n) = n


-- | 定期支払の条件。金額は1回分。
data PaymentTerms = PaymentTerms {
    paymentAmount :: Money
    , paymentCycle :: BillingCycle
    , firstPaymentOn :: Day
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 更新の条件。
data RenewalTerms
    = -- | 期間満了で終了する。
      NoRenewal
    | -- | 利用者が更新手続きをしないと終了する。
      ManualRenewal
    | -- | 解約を申し出ない限り、指定の月数だけ自動で更新される。
      AutoRenewal Int
    deriving stock (Data, Eq, Generic, Show)


-- | 利用者が入力する契約の内容。
data ContractInput = ContractInput {
    contractTitle :: Text
    , contractKind :: ContractKind
    , contractCounterparty :: Maybe CounterpartyId
    , contractStartsOn :: Day
    , contractEndsOn :: Maybe Day
    -- ^ 期間の定めがなければ 'Nothing'。
    , contractRenewal :: RenewalTerms
    , contractNoticeDays :: Int
    -- ^ 解約・更新拒否の申出期限（期間満了日の何日前までか）。0 以上。
    , contractPayment :: Maybe PaymentTerms
    , contractNote :: Maybe Text
    }
    deriving stock (Data, Eq, Generic, Show)


data Contract = Contract {
    contractId :: ContractId
    , contractContent :: ContractInput
    , contractEvidence :: [EvidenceId]
    -- ^ 契約書などの証憑（紐付けた順）。証憑の原本は証憑の集約が持つ。
    , terminatedOn :: Maybe Day
    , contractTerms :: Maybe AgreedTerms
    , contractSettlements :: [Settlement]
    -- ^ 予定の回と仕訳の対応付け（記録した順。取り消したものは含まない）
    , contractApportionments :: [Apportionment]
    -- ^ 前払・前受の期間配分（番号の順。終えたもの・取り消したものも残る）
    }
    deriving stock (Data, Eq, Generic, Show)


{- | 合意した返済の条件と、その後の変更（記録した順。設計書 6.34）。
利息の計算の約束も、契約ごとの条件としてここに記録する（DEC-045）。
-}
data AgreedTerms = AgreedTerms {
    agreedTerms :: FinancingTerms
    , agreedAmendments :: [RecordedAmendment]
    , counterpartySchedules :: [RecordedSchedule]
    -- ^ 相手方の返済予定表（番号の順。取り消したものも残る）
    }
    deriving stock (Data, Eq, Generic, Show)


data RecordedAmendment = RecordedAmendment {
    recordedAmendment :: Amendment
    , amendmentReason :: Reason
    }
    deriving stock (Data, Eq, Generic, Show)


newtype ContractState = ContractState (Map ContractId Contract)
    deriving stock (Data, Eq, Generic, Show)


-- | 次に記録する期間配分の番号。
nextApportionmentNumber :: Contract -> Int
nextApportionmentNumber = (+ 1) . maximum . (0 :) . map apportionmentNumber . contractApportionments


-- | その日に有効か（開始日以降、解約日より前。期間満了日は含む）。
isActiveOn :: Day -> Contract -> Bool
isActiveOn day c =
    contractStartsOn input <= day
        && maybe True (day <=) (contractEndsOn input)
        && maybe True (day <) (terminatedOn c)
    where
        input = contractContent c


{- | 解約・更新拒否の申出期限。期間の定めがなければ 'Nothing'。
申出期限を過ぎると自動更新が確定するため、期限エンジン（6.27）の対象になる。
-}
noticeDeadline :: Contract -> Maybe Day
noticeDeadline c =
    fmap
        (\end -> addDays (negate (toInteger (contractNoticeDays input))) end)
        (contractEndsOn input)
    where
        input = contractContent c


{- | 期間内の支払予定日。初回支払日から周期ごとに生成し、
契約終了日・解約日を過ぎた分は含めない。
-}
paymentDaysBetween :: Day -> Day -> Contract -> [Day]
paymentDaysBetween from end c = case contractPayment input of
    Nothing -> []
    Just terms ->
        takeWhile (<= limit)
            . dropWhile (< from)
            $ [ addGregorianMonthsClip (toInteger (n * cycleMonths (paymentCycle terms))) (firstPaymentOn terms)
              | n <- [0 ..]
              ]
    where
        input = contractContent c
        limit =
            minimum
                (end : maybe [] pure (contractEndsOn input) <> maybe [] (\d -> [addDays (-1) d]) (terminatedOn c))


-- | 契約の返済の予定。条件を記録していなければ 'Nothing'。
contractSchedule :: BusinessCalendar -> Contract -> Maybe (Either [ScheduleError] [PlannedLine])
contractSchedule calendar = fmap (agreedSchedule calendar Nothing) . contractTerms


{- | 条件・変更・相手方の予定表から導いた予定。

時点を指定すると、その日までに適用が始まった変更と、その日までに作られた予定表だけを使う。
-}
agreedSchedule
    :: BusinessCalendar -> Maybe Day -> AgreedTerms -> Either [ScheduleError] [PlannedLine]
agreedSchedule calendar asOf agreed =
    applyCounterpartySchedules changes (schedulesBy asOf agreed)
        <$> deriveSchedule calendar (agreedTerms agreed) (map snd changes)
    where
        changes = changesBy asOf agreed


-- | 条件が変わったために相手方の予定表を使わなくなり、新しいものを受け取っていない回。
paymentsAwaitingSchedule :: Maybe Day -> AgreedTerms -> [Int]
paymentsAwaitingSchedule asOf agreed = supersededPayments (changesBy asOf agreed) (schedulesBy asOf agreed)


-- | その日までに適用が始まった変更と、記録した順の番号。
changesBy :: Maybe Day -> AgreedTerms -> [(Int, Amendment)]
changesBy asOf agreed =
    [ (order, change)
    | (order, change) <- zip [0 ..] (map recordedAmendment (agreedAmendments agreed))
    , all (effectiveOn change <=) asOf
    ]


schedulesBy :: Maybe Day -> AgreedTerms -> [RecordedSchedule]
schedulesBy asOf agreed = [r | r <- counterpartySchedules agreed, all (scheduleMadeOn (recordedSchedule r) <=) asOf]


nextScheduleNumber :: AgreedTerms -> Int
nextScheduleNumber = (+ 1) . maximum . (0 :) . map recordedNumber . counterpartySchedules


{- | 別の契約の、今の利息の計算の約束を写す。同じ取引先の契約からだけ写せる。
写した値は写した先の条件になり、元の契約の変更には追従しない（DEC-045）。
-}
copyInterestConvention
    :: ContractId -> ContractId -> ContractState -> Either ContractError InterestConvention
copyInterestConvention from to state = do
    source <- found from
    target <- found to
    agreed <- maybe (Left (TermsNotAgreed from)) Right (contractTerms source)
    case (counterpartyOf source, counterpartyOf target) of
        (Just a, Just b) | a == b -> Right (foldl' amended (interest (agreedTerms agreed)) (agreedAmendments agreed))
        _ -> Left (ConventionFromAnotherCounterparty from)
    where
        found i = maybe (Left (ContractNotFound i)) Right (findContract i state)
        counterpartyOf = contractCounterparty . contractContent
        amended convention recorded = case recordedAmendment recorded of
            TermsAmended _ (ChangeInterest count method) -> convention {dayCount = count, rounding = method}
            _ -> convention


emptyContracts :: ContractState
emptyContracts = ContractState Map.empty


findContract :: ContractId -> ContractState -> Maybe Contract
findContract i (ContractState m) = Map.lookup i m


findAllContracts :: ContractState -> [Contract]
findAllContracts (ContractState m) = Map.elems m


-- | 他の集約を読む判断に必要な文脈。
data ContractContext = ContractContext {
    counterpartyExists :: CounterpartyId -> Bool
    , evidenceExists :: EvidenceId -> Bool
    , businessCalendar :: BusinessCalendar
    , settlingJournal :: Id 'KJournal -> Maybe SettlingJournal
    , statutoryOrder :: Day -> Maybe (LegalRuleRef, NonEmpty SettlementPurpose)
    -- ^ その日の支払いに使う、法令の充当の順序（帳簿が採用した規則）
    }


-- | 充てた順序や内訳の根拠の、利用者の選び方。法令の規則は、支払いの日から決まる。
data BasisInput = ByContract | ByAgreement Reason | ByLaw
    deriving stock (Data, Eq, Generic, Show)


data ContractCommand
    = RegisterContract ContractId ContractInput
    | ChangeContract ContractId ContractInput Reason
    | TerminateContract ContractId Day Reason
    | LinkContractEvidence ContractId EvidenceId Reason
    | UnlinkContractEvidence ContractId EvidenceId Reason
    | AgreeTerms ContractId FinancingTerms
    | AmendTerms ContractId Day TermsChange Reason
    | RecordPrepayment ContractId Day Prepayment Reason
    | -- | 内訳を省けば、残っている利息と元本にちょうど同じ額の明細を当てる
      AssignSettlement ContractId LineKey (Id 'KJournal) (Maybe (NonEmpty SettlementPart)) BasisInput
    | WithdrawSettlement ContractId LineKey (Id 'KJournal) Reason
    | StateCounterpartySchedule ContractId CounterpartySchedule
    | WithdrawCounterpartySchedule ContractId Int Reason
    | ApportionAmount ContractId ApportionmentTerms
    | -- | 契約・番号・サービスを受けなくなった最初の日・返された額
      EndApportionment ContractId Int Day Money Reason
    | RetractApportionment ContractId Int Reason
    deriving stock (Data, Eq, Generic, Show)


data ContractEvent
    = ContractRegistered ContractId ContractInput
    | ContractChanged ContractId ContractInput Reason
    | ContractTerminated ContractId Day Reason
    | ContractEvidenceLinked ContractId EvidenceId Reason
    | ContractEvidenceUnlinked ContractId EvidenceId Reason
    | ContractTermsAgreed ContractId FinancingTerms
    | ContractTermsAmended ContractId Day TermsChange Reason
    | PrepaymentAgreed ContractId Day Prepayment Reason
    | SettlementAssigned ContractId Settlement
    | SettlementWithdrawn ContractId LineKey (Id 'KJournal) Reason
    | CounterpartyScheduleStated ContractId Int CounterpartySchedule
    | CounterpartyScheduleWithdrawn ContractId Int Reason
    | AmountApportioned ContractId Int ApportionmentTerms
    | ApportionmentEnded ContractId Int Day Money Reason
    | ApportionmentCancelled ContractId Int Reason
    deriving stock (Data, Eq, Generic, Show)


data ContractError
    = DuplicateContractId ContractId
    | ContractNotFound ContractId
    | BlankContractTitle
    | ContractCounterpartyNotFound CounterpartyId
    | InvalidContractDates
    | InvalidNoticeDays
    | InvalidRenewalMonths
    | InvalidPaymentTerms
    | ContractAlreadyTerminated ContractId
    | ContractEvidenceNotFound EvidenceId
    | ContractEvidenceAlreadyLinked ContractId EvidenceId
    | ContractEvidenceNotLinked ContractId EvidenceId
    | TermsAlreadyAgreed ContractId
    | TermsNotAgreed ContractId
    | -- | 定額の支払条件と返済の条件は同時に持てない
      PaymentStatedTwice ContractId
    | ConventionFromAnotherCounterparty ContractId
    | TermsRejected ScheduleError
    | SettlementRejected SettlementError
    | ApportionmentRejected ApportionmentError
    | CounterpartyScheduleRejected CounterpartyScheduleError
    deriving stock (Data, Eq, Generic, Show)


validateInput :: ContractContext -> ContractInput -> Validation [ContractError] ()
validateInput context input =
    check (not (T.null (T.strip (contractTitle input)))) BlankContractTitle
        *> check
            (maybe True (contractStartsOn input <=) (contractEndsOn input))
            InvalidContractDates
        *> check (contractNoticeDays input >= 0) InvalidNoticeDays
        *> check renewalOk InvalidRenewalMonths
        *> check paymentOk InvalidPaymentTerms
        *> counterpartyOk
    where
        renewalOk = case contractRenewal input of
            AutoRenewal months -> months > 0
            _ -> True
        paymentOk = case contractPayment input of
            Nothing -> True
            Just terms ->
                cycleMonths (paymentCycle terms) > 0
                    && minor (paymentAmount terms) > 0
                    && contractStartsOn input <= firstPaymentOn terms
        counterpartyOk = case contractCounterparty input of
            Nothing -> check True BlankContractTitle
            Just cp -> check (counterpartyExists context cp) (ContractCounterpartyNotFound cp)


decide
    :: ContractContext -> ContractCommand -> ContractState -> Either [ContractError] [ContractEvent]
decide context command state = case command of
    RegisterContract i input ->
        toEither $
            [ContractRegistered i input]
                <$ ( check (isNothing (findContract i state)) (DuplicateContractId i)
                        *> validateInput context input
                   )
    ChangeContract i input r -> withContract i \c ->
        toEither $
            [ContractChanged i input r]
                <$ ( validateInput context input
                        *> check (maybe True (contractStartsOn input <) (terminatedOn c)) InvalidContractDates
                        *> check (isNothing (contractTerms c) || isNothing (contractPayment input)) (PaymentStatedTwice i)
                   )
    TerminateContract i day r -> withContract i \c ->
        toEither $
            [ContractTerminated i day r]
                <$ ( check (isNothing (terminatedOn c)) (ContractAlreadyTerminated i)
                        *> check (contractStartsOn (contractContent c) <= day) InvalidContractDates
                   )
    LinkContractEvidence i evidence r -> withContract i \c ->
        toEither $
            [ContractEvidenceLinked i evidence r]
                <$ ( check (evidenceExists context evidence) (ContractEvidenceNotFound evidence)
                        *> check
                            (evidence `notElem` contractEvidence c)
                            (ContractEvidenceAlreadyLinked i evidence)
                   )
    UnlinkContractEvidence i evidence r -> withContract i \c ->
        toEither $
            [ContractEvidenceUnlinked i evidence r]
                <$ check
                    (evidence `elem` contractEvidence c)
                    (ContractEvidenceNotLinked i evidence)
    AgreeTerms i terms -> withContract i \c ->
        toEither $
            [ContractTermsAgreed i terms]
                <$ ( check (isNothing (contractTerms c)) (TermsAlreadyAgreed i)
                        *> check (isNothing (contractPayment (contractContent c))) (PaymentStatedTwice i)
                        *> check (isNothing (terminatedOn c)) (ContractAlreadyTerminated i)
                        *> derivable terms []
                   )
    AmendTerms i day changed r ->
        [ContractTermsAmended i day changed r] <$ amendable i (TermsAmended day changed)
    RecordPrepayment i day prepayment r ->
        [PrepaymentAgreed i day prepayment r] <$ amendable i (PrincipalPrepaid day prepayment)
    AssignSettlement i key entry parts basis -> withContract i \c -> do
        agreed <- termsOf i c
        journal <-
            rejecting (maybe (Left (SettlingJournalNotFound entry)) Right (settlingJournal context entry))
        planned <- plannedLine agreed key
        let
            earlier = effectiveSettlements context agreed key c
            order = statutoryOrder context (journalOn journal)
        rejecting do
            when
                (any (\s -> settledLine s == key && settledBy s == entry) (contractSettlements c))
                (Left (AlreadyMatched key entry))
            when
                (journalOn journal < openingOn (opening (agreedTerms agreed)))
                (Left (PaidBeforeOpening (journalOn journal)))
        recorded <- rejecting do
            chosen <-
                maybe (exactParts (side (agreedTerms agreed)) entry journal (owedFor planned earlier)) Right parts
            grounds <- case basis of
                ByContract -> Right AgreedInContract
                ByAgreement reason -> Right (AgreedByParties reason)
                ByLaw -> maybe (Left (NoStatutoryOrder (journalOn journal))) (Right . StatutoryOrder . fst) order
            Right (Settlement key entry chosen grounds)
        case validateSettlement
            (side (agreedTerms agreed))
            (snd <$> order)
            journal
            (settlementsBy entry state)
            planned
            earlier
            recorded of
            [] -> Right [SettlementAssigned i recorded]
            problems -> Left (map SettlementRejected problems)
    WithdrawSettlement i key entry r -> withContract i \c ->
        if any (\s -> settledLine s == key && settledBy s == entry) (contractSettlements c)
            then Right [SettlementWithdrawn i key entry r]
            else Left [SettlementRejected (SettlementNotMatched key entry)]
    StateCounterpartySchedule i schedule -> withContract i \c -> do
        agreed <- termsOf i c
        planned <- first (map TermsRejected) (calculated agreed)
        case [ ContractEvidenceNotFound (scheduleEvidence schedule)
             | not (evidenceExists context (scheduleEvidence schedule))
             ]
            <> map CounterpartyScheduleRejected (validateCounterpartySchedule planned schedule) of
            [] -> Right [CounterpartyScheduleStated i (nextScheduleNumber agreed) schedule]
            problems -> Left problems
    WithdrawCounterpartySchedule i n r -> withContract i \c -> do
        agreed <- termsOf i c
        case find ((== n) . recordedNumber) (counterpartySchedules agreed) of
            Nothing -> Left [CounterpartyScheduleRejected (NoSuchCounterpartySchedule n)]
            Just found
                | isNothing (withdrawnFor found) -> Right [CounterpartyScheduleWithdrawn i n r]
                | otherwise -> Left [CounterpartyScheduleRejected (CounterpartyScheduleAlreadyWithdrawn n)]
    ApportionAmount i terms -> withContract i \c ->
        case [ContractAlreadyTerminated i | maybe False (<= rangeStart (servicePeriod terms)) (terminatedOn c)]
            <> map ApportionmentRejected (validateApportionment terms) of
            [] -> Right [AmountApportioned i (nextApportionmentNumber c) terms]
            problems -> Left problems
    EndApportionment i n on refund r ->
        [ApportionmentEnded i n on refund r] <$ changing i n (endApportionment on refund r)
    RetractApportionment i n r ->
        [ApportionmentCancelled i n r] <$ changing i n (retractApportionment r)
    where
        rejecting = first (pure . SettlementRejected)
        changing i n change = withContract i \c ->
            first (map ApportionmentRejected) $
                maybe
                    (Left [NoSuchApportionment n])
                    change
                    (find ((== n) . apportionmentNumber) (contractApportionments c))
        termsOf i c = maybe (Left [TermsNotAgreed i]) Right (contractTerms c)
        plannedLine agreed key = do
            planned <-
                first
                    (map TermsRejected)
                    (agreedSchedule (businessCalendar context) Nothing agreed)
            rejecting (maybe (Left (NoSuchPayment key)) Right (find ((== key) . lineKey) planned))
        -- 相手方の予定表に置き換える前の、計算した予定
        calculated agreed =
            deriveSchedule
                (businessCalendar context)
                (agreedTerms agreed)
                (map recordedAmendment (agreedAmendments agreed))
        amendable i amendment = withContract i \c -> case contractTerms c of
            Nothing -> Left [TermsNotAgreed i]
            Just agreed ->
                toEither
                    (derivable (agreedTerms agreed) (map recordedAmendment (agreedAmendments agreed) <> [amendment]))
        -- 記録できるのは、予定表を最後まで計算できる条件だけ（PS4）
        derivable terms amendments =
            either
                (traverse_ (check False . TermsRejected))
                (const (ok ()))
                (deriveSchedule (businessCalendar context) terms amendments)
        withContract
            :: forall r. ContractId -> (Contract -> Either [ContractError] r) -> Either [ContractError] r
        withContract i k = maybe (Left [ContractNotFound i]) k (findContract i state)


{- | その回に充てた対応付けのうち、今も有効なもの。

取り消した仕訳・捨てた下書きと、明細が内訳を支えなくなったものは数えない。
確定を待つ下書きは数える（同じ残りから、二つ目の候補を作らないため）。
-}
effectiveSettlements :: ContractContext -> AgreedTerms -> LineKey -> Contract -> [Settlement]
effectiveSettlements context agreed key c =
    [ settlement
    | settlement <- contractSettlements c
    , settledLine settlement == key
    , Just journal <- [settlingJournal context (settledBy settlement)]
    , journalStanding journal /= StandsCancelled
    , isSupportedBy (side (agreedTerms agreed)) journal settlement
    ]


-- | その仕訳を使う対応付け（契約を問わない）。
settlementsBy :: Id 'KJournal -> ContractState -> [Settlement]
settlementsBy entry state =
    [s | c <- findAllContracts state, s <- contractSettlements c, settledBy s == entry]


-- | 検証済みのイベントを反映する。検証はしない（設計書 4.3 規則1）。
applyEvent :: ContractState -> ContractEvent -> ContractState
applyEvent (ContractState m) = \case
    ContractRegistered i input -> ContractState (Map.insert i (Contract i input [] Nothing Nothing [] []) m)
    ContractChanged i input _ -> ContractState (Map.adjust (\c -> c {contractContent = input}) i m)
    ContractTerminated i day _ -> ContractState (Map.adjust (\c -> c {terminatedOn = Just day}) i m)
    ContractEvidenceLinked i evidence _ ->
        ContractState (Map.adjust (\c -> c {contractEvidence = contractEvidence c <> [evidence]}) i m)
    ContractEvidenceUnlinked i evidence _ ->
        ContractState
            (Map.adjust (\c -> c {contractEvidence = filter (/= evidence) (contractEvidence c)}) i m)
    ContractTermsAgreed i terms ->
        ContractState (Map.adjust (\c -> c {contractTerms = Just (AgreedTerms terms [] [])}) i m)
    ContractTermsAmended i day changed r -> amendedWith i (RecordedAmendment (TermsAmended day changed) r)
    PrepaymentAgreed i day prepayment r -> amendedWith i (RecordedAmendment (PrincipalPrepaid day prepayment) r)
    SettlementAssigned i settlement ->
        ContractState
            (Map.adjust (\c -> c {contractSettlements = contractSettlements c <> [settlement]}) i m)
    SettlementWithdrawn i key entry _ ->
        ContractState
            ( Map.adjust
                ( \c ->
                    c {
                        contractSettlements =
                            filter (\s -> (settledLine s, settledBy s) /= (key, entry)) (contractSettlements c)
                        }
                )
                i
                m
            )
    CounterpartyScheduleStated i n schedule ->
        onTerms i \agreed ->
            agreed {
                counterpartySchedules =
                    counterpartySchedules agreed
                        <> [RecordedSchedule n schedule (length (agreedAmendments agreed)) Nothing]
                }
    CounterpartyScheduleWithdrawn i n r ->
        onTerms i \agreed ->
            agreed {
                counterpartySchedules =
                    [ if recordedNumber s == n then s {withdrawnFor = Just r} else s
                    | s <- counterpartySchedules agreed
                    ]
                }
    AmountApportioned i n terms ->
        ContractState
            ( Map.adjust
                (\c -> c {contractApportionments = contractApportionments c <> [Apportionment n terms Apportioning]})
                i
                m
            )
    ApportionmentEnded i n on refund r -> standing i n (EndedEarly on refund r)
    ApportionmentCancelled i n r -> standing i n (ApportionmentRetracted r)
    where
        standing i n status =
            ContractState
                ( Map.adjust
                    ( \c ->
                        c {
                            contractApportionments =
                                [ if apportionmentNumber a == n then a {apportionmentStatus = status} else a
                                | a <- contractApportionments c
                                ]
                            }
                    )
                    i
                    m
                )
        onTerms i change = ContractState (Map.adjust (\c -> c {contractTerms = change <$> contractTerms c}) i m)
        amendedWith i recorded = onTerms i (append recorded)
        append recorded agreed = agreed {agreedAmendments = agreedAmendments agreed <> [recorded]}
