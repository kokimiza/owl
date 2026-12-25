-- | 各集約の判断に渡す、他の集約の事実（帳簿の状態から組み立てる）。
module Domain.Book.Context
    ( taxpayerContext
    , taxContext
    , preservationContext
    , storageContext
    , redactionContext
    , assessmentContext
    , findBookPeriod
    , bookPoliciesDuring
    , reconciliationContext
    , accountUsage
    , ruleProposalFor
    , deadlineRuleSets
    , deadlineContext
    , contractContext
    , managementContext
    )
where

import Data.Foldable (find, toList)
import Data.Maybe (isJust, listToMaybe)
import Data.Time.Calendar (Day)
import Data.Time.Clock (utctDay)

import Data.Map.Strict qualified as Map

import Domain.Book.State
import Domain.Shared.DateRange (DateRange, containsDay, mkDateRange, rangeEnd, rangeStart)
import Domain.Shared.Id
import Domain.Shared.Money (minor, toMoney)
import Domain.Shared.Ref (EntityRef (..))

import Domain.Assessment qualified as A
import Domain.Book.Account qualified as Account
import Domain.Clearing qualified as Clearing
import Domain.Closing qualified as Closing
import Domain.Contract qualified as Contract
import Domain.Contract.SettlementService qualified as SettlementService
import Domain.Deadline qualified as Deadline
import Domain.Decision qualified as Decision
import Domain.Evidence qualified as Evidence
import Domain.Fact qualified as Fact
import Domain.Ingestion qualified as Ingestion
import Domain.Ledger.Journal qualified as Journal
import Domain.LegalRule qualified as LegalRule
import Domain.Management qualified as Management
import Domain.Master.Counterparty qualified as Counterparty
import Domain.Period.FiscalYear qualified as Period
import Domain.Policy qualified as Policy
import Domain.Preservation qualified as Preservation
import Domain.Reconciliation qualified as Reconciliation
import Domain.Redaction qualified as Redaction
import Domain.Reporting qualified as Report
import Domain.Shared.Money qualified as Money
import Domain.Storage qualified as Storage
import Domain.Tax qualified as Tax
import Domain.Taxpayer qualified as Taxpayer


{- | 課税期間の属性ごとに、帳簿が採用した規則の組から期限の規則を供給する。
課税期間の末日に効力のある規則だけを使う。属性が指す組を帳簿が採用していなければ、
黙って別の版で代用せず、その版を 'Left' で返す。
-}
deadlineRuleSets
    :: BookState -> [Either LegalRule.RuleSetVersion (Taxpayer.PeriodProfile, [Deadline.DeadlineRule])]
deadlineRuleSets state =
    [ maybe
        (Left version)
        (Right . (profile,) . rulesFor profile)
        (LegalRule.findRuleSet version (bookLegalRules state))
    | profile <- maybe [] Taxpayer.currentProfiles (Taxpayer.findTaxpayer (bookTaxpayer state))
    , let
        version = Taxpayer.profileRules profile
    ]
    where
        rulesFor profile set =
            [ rule
            | legal <- LegalRule.ruleSetRules set
            , LegalRule.isEffectiveOn (rangeEnd (Taxpayer.profileRange profile)) legal
            , Just rule <- [Deadline.deadlineRuleFromLegalRule legal]
            ]


{- | 期限の判断に必要な事実：帳簿から導出できる期限か。
税務系は課税期間と規則の組から、契約系は契約と期限日から一意に決まるので、期間を区切って探さない。
-}
deadlineContext :: BookState -> Deadline.DeadlineContext
deadlineContext state = Deadline.DeadlineContext \case
    key@(Deadline.TaxDeadlineKey _ period) ->
        key
            `elem` [ Deadline.deadlineKey deadline
                   | Right (profile, rules) <- deadlineRuleSets state
                   , Taxpayer.profilePeriod profile == period
                   , deadline <- Deadline.taxDeadlines rules [profile]
                   ]
    key@(Deadline.ContractDeadlineKey contract _ due) ->
        key
            `elem` map
                Deadline.deadlineKey
                ( Deadline.deriveContractDeadlines
                    due
                    due
                    (toList (Contract.findContract contract (bookContracts state)))
                )


-- | 納税者の判断に必要な、会計年度・規則の組・証憑の事実。
taxpayerContext :: BookState -> Taxpayer.TaxpayerContext
taxpayerContext state =
    Taxpayer.TaxpayerContext
        (\i -> any ((== i) . Period.fiscalYearId) (Period.fiscalYears (bookYears state)))
        (`LegalRule.findRuleSet` bookLegalRules state)
        (flip entityExists state . RefEvidence)


-- | 税務の判断に必要な、対象・証憑・課税期間の属性・規則の組。
taxContext :: BookState -> Tax.TaxContext
taxContext state =
    Tax.TaxContext
        (flip entityExists state)
        (flip entityExists state . RefEvidence)
        (\p -> Taxpayer.findTaxpayer (bookTaxpayer state) >>= Taxpayer.findProfile p)
        (`LegalRule.findRuleSet` bookLegalRules state)
        (flip entityExists state . RefCounterparty)
        ( \p ->
            Taxpayer.selectedMethod . Taxpayer.methodSelection
                <$> (Taxpayer.findTaxpayer (bookTaxpayer state) >>= listToMaybe . Taxpayer.methodHistory p)
        )
        ( \p ->
            maybe
                Money.Down
                (Policy.policyRounding . Policy.versionContent)
                ( do
                    profile <- Taxpayer.findTaxpayer (bookTaxpayer state) >>= Taxpayer.findProfile p
                    Policy.applicablePolicy (rangeStart (Taxpayer.profileRange profile)) (bookPolicies state)
                )
        )


-- | 法定保存の判断に必要な、他の集約の事実（証憑・納税者の属性・規則の組・事業年度・所在）。
preservationContext :: BookState -> Preservation.PreservationContext
preservationContext state =
    Preservation.PreservationContext {
        Preservation.evidenceFacts = \e -> do
            evidence <- Evidence.findEvidence e (bookEvidence state)
            let
                acquisition = Evidence.artifactAcquisition (Evidence.originalArtifact evidence)
            pure
                ( Preservation.EvidenceFacts
                    (Evidence.acquisitionMethod acquisition)
                    (utctDay (Evidence.acquiredAt acquisition))
                    (Evidence.acquisitionScan acquisition)
                    (Just (Evidence.evidenceKind evidence))
                )
        , Preservation.profileOf = \p -> taxpayer >>= Taxpayer.findProfile p
        , Preservation.profileOn = \d -> taxpayer >>= Taxpayer.findProfileOn d
        , Preservation.ruleSetOf = (`LegalRule.findRuleSet` bookLegalRules state)
        , Preservation.businessYearOf = \profile -> case Taxpayer.profileTaxpayerType profile of
            LegalRule.IndividualBusiness -> Just (Taxpayer.profileRange profile)
            LegalRule.Corporation -> do
                year <-
                    find
                        ((== Taxpayer.profileFiscalYear profile) . Period.fiscalYearId)
                        (Period.fiscalYears (bookYears state))
                mkDateRange (Period.yearStart year) (Period.yearEnd year)
        , Preservation.locationFacts = \e ->
            [ Preservation.LocationFact
                (Storage.locationId l)
                (Storage.observedAvailability observation)
                (Storage.observedAt observation)
                (Storage.lastVerifiedAt l)
            | l <- Storage.findActiveLocationsOf e (bookStorage state)
            , Just observation <- [Storage.currentObservation l]
            ]
        , Preservation.locationOf = \l ->
            Storage.locationEvidence . Storage.locationInput <$> Storage.findLocation l (bookStorage state)
        }
    where
        taxpayer = Taxpayer.findTaxpayer (bookTaxpayer state)


storageContext :: BookState -> Storage.StorageContext
storageContext state =
    Storage.StorageContext {
        Storage.artifactOf = \e -> do
            artifact <- Evidence.originalArtifact <$> Evidence.findEvidence e (bookEvidence state)
            pure (Evidence.artifactId artifact, Evidence.artifactHash artifact)
        , Storage.mayRemoveLocation = \d e ->
            null (Preservation.releaseBlockers (preservationContext state) d e (bookPreservation state))
        }


redactionContext :: BookState -> Redaction.RedactionContext
redactionContext state =
    Redaction.RedactionContext {
        Redaction.artifactOf = \e ->
            Evidence.artifactId . Evidence.originalArtifact <$> Evidence.findEvidence e (bookEvidence state)
        , Redaction.blockersOn = \d e -> Preservation.releaseBlockers (preservationContext state) d e (bookPreservation state)
        , Redaction.activeLocationsOf =
            map Storage.locationId . (`Storage.findActiveLocationsOf` bookStorage state)
        , Redaction.booksRetentionOn = Preservation.booksRetention (preservationContext state)
        }


assessmentContext :: BookState -> A.AssessmentContext
assessmentContext state =
    A.AssessmentContext
        periodFor
        (fmap Policy.versionRef . flip Policy.applicablePolicy (bookPolicies state))
    where
        periodFor ref = do
            date <- case ref of
                RefFact i ->
                    Fact.occurredOn . Fact.dates . Fact.revisionContent . Fact.currentRevision
                        <$> Fact.findFact i (bookFacts state)
                RefDecision i ->
                    Decision.inputEffectiveOn . Decision.decisionInput <$> Decision.findDecision i (bookDecisions state)
                RefJournal i -> Journal.accountingDate <$> Journal.findEntry i (bookLedger state)
                _ -> Nothing
            Period.InPeriod period _ <- pure (findBookPeriod state date)
            let
                closures = filter (containsDayAt date . Closing.closeCoverage) (Closing.allCloses (bookClosings state))
                current =
                    find
                        ( \c -> Closing.closeStatus c == Closing.Active && Closing.closeTarget c == Closing.MonthlyPeriod period
                        )
                        closures
                covers report = case Report.reportRange (Report.finalizedSpec report) of
                    Report.During range -> containsDay range date
                    Report.AsOfDay end -> samePeriod period end || any (elem (Report.finalizedId report) . Closing.closeReports) closures
            pure
                ( A.AffectedPeriod
                    period
                    (Closing.closeId <$> current)
                    [(Report.finalizedId r, stage r) | r <- Report.allReports (bookReports state), covers r]
                )
        containsDayAt = flip containsDay
        samePeriod period date = case findBookPeriod state date of
            Period.InPeriod p _ -> p == period
            Period.NoFiscalYear -> False
        stage r
            | not (null (Report.issuances r)) = A.Issued
            | isJust (Report.approvedOn r) = A.Approved
            | otherwise = A.Finalized


findBookPeriod :: BookState -> Day -> Period.PeriodLookupResult
findBookPeriod state date = Period.findPeriod (Closing.closedPeriods (bookClosings state)) date (bookYears state)


bookPoliciesDuring :: DateRange -> BookState -> [PolicyRef]
bookPoliciesDuring range = map Policy.versionRef . Policy.policyVersionsDuring range . bookPolicies


reconciliationContext :: BookState -> Reconciliation.ReconciliationContext
reconciliationContext state = Reconciliation.ReconciliationContext side source (bookLedger state) trace evidence
    where
        side i = do
            account <- Account.findAccount i (bookChart state)
            if Account.reconcilable account && Account.postable account
                then Just (Account.deriveNormalSide account)
                else Nothing
        source i = do
            batch <- Ingestion.findImport i (bookIngestion state)
            let
                coverage = case Ingestion.batchCoverage batch of
                    Just (Ingestion.DeclaredCoverage range) -> Just range
                    Just (Ingestion.InferredCoverage range) -> Just range
                    Nothing -> Nothing
            pure
                ( Reconciliation.StatementSource
                    (Ingestion.batchAccount batch)
                    coverage
                    [ Reconciliation.StatementObservation
                        (Ingestion.observationId observation)
                        (Ingestion.rowDate row)
                        (Ingestion.rowAmount row)
                        (Ingestion.rowBalance row)
                        matched
                    | observation <- Ingestion.findBatchObservations i (bookIngestion state)
                    , Just matched <- [traceable (Ingestion.observationResolution observation)]
                    , let
                        row = Ingestion.observationNormalized observation
                    ]
                )
        traceable (Ingestion.Duplicate _ _) = Nothing
        traceable (Ingestion.Ignored _) = Nothing
        traceable (Ingestion.Identified i _ _) = Just (Just i)
        traceable Ingestion.Unresolved = Just Nothing
        trace i = Decision.confirmedDecisionsForFact i (bookDecisions state)
        evidence i =
            (Evidence.evidenceStatus <$> Evidence.findEvidence i (bookEvidence state)) == Just Evidence.Current


accountUsage :: BookState -> Account.AccountId -> Account.AccountUsage
accountUsage state account = Account.AccountUsage balanceIsZero (any hasRemaining lines')
    where
        ledger = bookLedger state
        balanceIsZero = Map.findWithDefault 0 account (Journal.deriveNetByAccount ledger) == 0
        lines' = concatMap Journal.lineIds (Journal.findActiveEntries ledger)
        hasRemaining line = case Clearing.findOpenItem (bookChart state) ledger line of
            Just item
                | Clearing.itemAccount item == account ->
                    let
                        allocated =
                            sum
                                (map (Clearing.calculateAllocatedOn line) (Clearing.findActiveClearingsOn line (bookClearing state)))
                    in
                        allocated < minor (toMoney (Clearing.originalAmount item))
            _ -> False


{- | 事実に対する判断規則の提案（6.7.5）。事実の発生日に適用される方針の版で評価する。
提案は確定せず、複数一致では提案を作らない。
-}
ruleProposalFor :: BookState -> Fact.FactId -> Maybe Account.AccountId -> Policy.RuleApplication
ruleProposalFor state factId sourceAccount =
    case Fact.findFact factId (bookFacts state) of
        Nothing -> Policy.NoRuleMatched
        Just fact ->
            let
                content = Fact.revisionContent (Fact.currentRevision fact)
            in
                case Policy.applicablePolicy (Fact.occurredOn (Fact.dates content)) (bookPolicies state) of
                    Nothing -> Policy.NoRuleMatched
                    Just version -> Policy.applyRules version (Policy.RuleInput content sourceAccount)


-- | 契約の判断に必要な、契約の外の事実。
contractContext :: BookState -> Contract.ContractContext
contractContext state =
    Contract.ContractContext {
        Contract.counterpartyExists = \cp -> isJust (Counterparty.findCounterparty cp (bookCounterparties state))
        , Contract.evidenceExists = \evidence -> isJust (Evidence.findEvidence evidence (bookEvidence state))
        , Contract.businessCalendar = Deadline.bankBusinessDay
        , Contract.settlingJournal = SettlementService.settlingJournalIn (bookLedger state)
        , Contract.statutoryOrder = \day -> do
            rule <- LegalRule.latestAdoptedRule allocationOrderRule day (bookLegalRules state)
            case LegalRule.value rule of
                LegalRule.AllocationOrder order -> Just (LegalRule.ruleRef rule, order)
                _ -> Nothing
        }
    where
        allocationOrderRule = LegalRule.constantRuleId "civil-code.payment-allocation"


managementContext :: BookState -> Management.ManagementContext
managementContext state =
    Management.ManagementContext
        (bookOffices state)
        (bookLedger state)
        (bookJournalTemplates state)
        (findBookPeriod state)
