-- | 事実・証憑・法定保存の、並べ方を変えて試す記録（FR-EYR-118）。
module EvidenceSteps
    ( evidenceBook
    , evidenceCommands
    , hasFact
    , hasEvidence
    , hasAssessed
    )
where

import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.Map.Strict (Map)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), addUTCTime)
import Data.Word (Word64)
import Domain.Book
import Domain.Book.Step (Judged (..))
import Domain.Event (DomainEvent (..))
import Domain.LegalRule (LegalRuleCommand (..), RuleSet, TaxpayerType (..), ruleSetVersion)
import Domain.Period.FiscalYear (FiscalYearId (..))
import Domain.Preservation.Reassessment (latestAssessment, verificationFreshness)
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.DateRange (mkDateRange)
import Domain.Shared.Id (Id)
import Domain.Shared.Money (Currency (..), Money (..))
import Domain.Shared.Reason (mkReason)
import Domain.Shared.Ref (EntityRef (..))
import Domain.Storage (FailureReason (..), VerificationResult (..))
import Eyrie (CommitId)
import Test.QuickCheck

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Domain.Evidence qualified as Evidence
import Domain.Fact qualified as Fact
import Domain.Master.Counterparty qualified as Counterparty
import Domain.Preservation qualified as Preservation
import Domain.Taxpayer qualified as Taxpayer

import LedgerSteps (ledgerBook)
import Steps


-- | 事実と証憑、納税者の属性がある帳簿。属性は一度訂正してある。
evidenceBook :: RuleSet -> Either String (Judged CommitId)
evidenceBook rules = do
    base <- ledgerBook
    reason <- first show (mkReason "理由一")
    range <-
        maybe (Left "range") Right (mkDateRange (fromGregorian 2027 1 1) (fromGregorian 2027 12 31))
    period <- maybe (Left "period") Right (Taxpayer.mkTaxPeriodId "TP2027")
    let
        profile filing =
            Taxpayer.PeriodProfile {
                Taxpayer.profilePeriod = period
                , Taxpayer.profileRange = range
                , Taxpayer.profileTaxpayerType = IndividualBusiness
                , Taxpayer.profileFiling = filing
                , Taxpayer.profileConsumptionTax = Taxpayer.ExemptBusiness
                , Taxpayer.profileInvoice = Taxpayer.NotRegistered
                , Taxpayer.profileFiscalYear = FiscalYearId "FY2027"
                , Taxpayer.profileRules = ruleSetVersion rules
                , Taxpayer.profileBaseTaxableSales = Nothing
                , Taxpayer.profileBaseSales = Just (Money JPY 1000)
                , Taxpayer.profileFilingExtension = 0
                }
        run judged command = do
            events <- first show (decide command (judgedBook judged))
            pure judged {judgedBook = foldl' applyEvent (judgedBook judged) events}
    foldM
        run
        base
        ( [ WriteLegalRules (AdoptRuleSet rules)
          , WriteTaxpayer (Taxpayer.RegisterTaxpayer (i' 60) (Taxpayer.TaxpayerInput "納税者" Nothing Taxpayer.JP))
          , WriteTaxpayer (Taxpayer.RecordPeriodProfile (profile Taxpayer.BlueReturn))
          , WriteTaxpayer (Taxpayer.CorrectPeriodProfile (profile Taxpayer.WhiteReturn) reason)
          ]
            <> [ WriteCounterparty
                    (Counterparty.RegisterCounterparty (i' n) (Counterparty.namedCounterparty name))
               | (n, name) <- [(61, "甲"), (62, "乙")]
               ]
            <> [ WriteFact (Fact.RecordFact known (i' n) status (Fact.Manual reason) (factOf 1000))
               | (n, status) <- [(40, Fact.AsConfirmed), (41, Fact.AsConfirmed), (42, Fact.AsDraft)]
               ]
            <> [ WriteEvidence (Evidence.AcquireEvidence (i' n) original)
               | (n, c) <- [(70, 'a'), (71, 'b')]
               , Just original <- [originalOf (n + 10) c]
               ]
            <> [WritePreservation (Preservation.ClassifyEvidence (i' 70) Nothing)]
            <> [WritePreservation (Preservation.EstablishObligation (i' 75) (i' 70) period obligationInput)]
        )


known :: Fact.KnowledgeInput
known = Fact.KnowledgeInput (fromGregorian 2027 1 5) Nothing


factOf :: Integer -> Fact.FactContent
factOf n =
    Fact.FactContent
        Fact.Purchase
        (Fact.FactDates (fromGregorian 2027 1 5) Nothing Nothing Nothing Nothing)
        "購入"
        Nothing
        (Money JPY n)
        []
        Nothing


originalOf :: Word64 -> Char -> Maybe Evidence.EvidenceInput
originalOf artifact c = do
    hash <- either (const Nothing) Just (Evidence.mkContentHash (T.replicate 64 (T.singleton c)))
    pure
        (Evidence.electronicOriginal (i' artifact) hash 10 "a.pdf" noon (declaredUser "試験") Evidence.Invoice)


noon :: UTCTime
noon = UTCTime (fromGregorian 2027 1 5) 43200


obligationInput :: Preservation.ObligationInput
obligationInput =
    Preservation.ObligationInput
        Preservation.OtherDocuments
        (Just (fromGregorian 2027 1 5))
        (Just True)
        Nothing


-- | 同じ事実・証憑に当たりやすいよう、値と理由の選択肢を少なくする。
evidenceCommands :: CommitId -> BookState -> Gen [BookCommand]
evidenceCommands name state =
    frequency
        [ (1, one' WriteFact (Fact.RecordFact known new Fact.AsDraft . Fact.Manual <$> why <*> content))
        , (3, one' WriteFact (Fact.EditDraftFact <$> fact <*> content))
        , (2, one' WriteFact (Fact.ConfirmFact <$> fact))
        , (1, one' WriteFact (Fact.DiscardDraftFact <$> fact))
        ,
            ( 3
            , one' WriteFact (Fact.ReviseFact known <$> fact <*> pure Fact.CorrectsRecord <*> content <*> why)
            )
        , (2, one' WriteFact (Fact.RetractFact known <$> fact <*> why))
        ,
            ( 3
            , one'
                WriteFact
                (Fact.LinkFacts new <$> fact <*> fact <*> elements [Fact.Settles, Fact.RelatedTo] <*> pure Nothing)
            )
        , (2, one' WriteFact (Fact.RevokeFactLink <$> factLink <*> why))
        ,
            ( 2
            , one'
                WriteEvidence
                (Evidence.AcquireEvidence <$> elements [new, i' 72] <*> elements (mapMaybe (originalOf 82) "cd"))
            )
        , (2, one' WriteEvidence (Evidence.RecordDocumentFields <$> evidence <*> fields))
        , (3, one' WriteEvidence (Evidence.ConfirmDocumentFields <$> evidence <*> fields))
        , (3, one' WriteEvidence (Evidence.SupersedeEvidence <$> evidence <*> evidence <*> why))
        , (2, one' WriteEvidence (Evidence.WithdrawEvidence <$> evidence <*> why))
        , (5, one' WriteEvidence (Evidence.LinkEvidence new . RefFact <$> fact <*> evidence))
        , (2, one' WriteEvidence (Evidence.UnlinkEvidence <$> link <*> why))
        ,
            ( 4
            , one'
                WriteEvidence
                ((\f -> Evidence.WaiveEvidence new (RefFact f) Evidence.NotRequired) <$> fact <*> why)
            )
        , (2, one' WriteEvidence (Evidence.RevokeWaiver <$> link <*> why))
        ,
            ( 3
            , one'
                WriteEvidence
                ( Evidence.ChangeEvidenceCounterparty
                    <$> evidence
                    <*> elements [Nothing, Just (i' 61), Just (i' 62)]
                    <*> why
                )
            )
        , (3, one' WritePreservation (Preservation.ClassifyEvidence <$> evidence <*> requested))
        ,
            ( 3
            , one'
                WritePreservation
                ((\e p -> Preservation.EstablishObligation new e p obligationInput) <$> evidence <*> period)
            )
        , (1, one' WritePreservation (Preservation.RecalculateRetention <$> obligation <*> why))
        ,
            ( 2
            , one'
                WritePreservation
                ((\o r -> Preservation.ReleaseObligation o r (fromGregorian 2060 1 1)) <$> obligation <*> why)
            )
        , (3, one' WritePreservation (Preservation.RecordPreservation <$> measured))
        ,
            ( 2
            , do
                range <- elements (mapMaybe (mkDateRange (fromGregorian 2027 1 1)) [fromGregorian 2027 12 31])
                result <- elements [Passed, Failed HashMismatch]
                record <- measured
                e <- evidence
                pure [WritePreservation (Preservation.RecordInspectionExport range e result record)]
            )
        ,
            ( 3
            , one'
                WritePreservation
                ( (\p a -> Preservation.DeclarePractice p (Preservation.PracticeDeclaration a Map.empty))
                    <$> period
                    <*> elements [Preservation.SearchFunction, Preservation.SalesThresholdExemption]
                )
            )
        ,
            ( 8
            , do
                e <- evidence
                seconds <- elements [0, 60, 120]
                replacing <- arbitrary
                let
                    latest = Preservation.complianceId <$> latestAssessment e (bookPreservation state)
                pure
                    [ WritePreservation
                        ( Preservation.AssessCompliance
                            new
                            e
                            (addUTCTime (fromInteger seconds) noon)
                            verificationFreshness
                            (if replacing then latest else Nothing)
                        )
                    ]
            )
        ]
    where
        one' wrap = fmap (pure . wrap)
        new :: Id k
        new = fresh name
        why = elements (mapMaybe (either (const Nothing) Just . mkReason) ["理由一", "理由二"])
        content = factOf <$> elements [300, 1000]
        fact = elements (new : Fact.allFactIds (bookFacts state))
        factLink = elements (new : map Fact.factLinkId (Fact.allFactLinks (bookFacts state)))
        evidence = elements (new : Evidence.findAllEvidenceIds (bookEvidence state))
        link =
            elements
                ( new
                    : map Evidence.linkId (Evidence.findAllLinks (bookEvidence state))
                        <> map Evidence.waiverId (Evidence.findAllWaivers (bookEvidence state))
                )
        fields =
            (\n -> Evidence.noDocumentFields {Evidence.dfAmount = Just (Money JPY n)}) <$> elements [300, 1000]
        requested =
            oneof
                [ pure Nothing
                , (\p r -> Just (p, r))
                    <$> elements [Preservation.NonStatutoryReference, Preservation.ElectronicTransactionPreservation]
                    <*> why
                ]
        period = elements (mapMaybe Taxpayer.mkTaxPeriodId ["TP2027"])
        obligation =
            elements
                (new : map Preservation.obligationId (Preservation.allObligations (bookPreservation state)))
        measured = do
            e <- evidence
            kind <-
                elements
                    [ Preservation.SearchIndexBuilt
                    , Preservation.TamperPrevention Preservation.TimestampReceived
                    , Preservation.ExportedForInspection
                    ]
            pure
                Preservation.PreservationRecord {
                    Preservation.recordId = new
                    , Preservation.recordEvidence = e
                    , Preservation.recordObligation = Nothing
                    , Preservation.recordMeasure = kind
                    , Preservation.recordPerformedAt = noon
                    , Preservation.recordPerformedBy = declaredUser "試験"
                    , Preservation.recordDetail = "措置" :: Text
                    , Preservation.recordLocation = Nothing
                    }


hasFact, hasEvidence, hasAssessed :: Map CommitId Written -> Bool
hasFact = wroteAny \case FactEvent _ -> True; _ -> False
hasEvidence = wroteAny \case EvidenceEvent _ -> True; _ -> False
hasAssessed = wroteAny \case PreservationEvent (Preservation.ComplianceAssessed _) -> True; _ -> False
