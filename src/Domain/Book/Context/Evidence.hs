-- | 法定保存・保存先・秘匿の判断に渡す、証憑と所在の事実（設計書 6.20・6.21）。
module Domain.Book.Context.Evidence
    ( preservationContext
    , contextsOfPeriod
    , storageContext
    , redactionContext
    )
where

import Data.Foldable (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Clock (utctDay)

import Domain.Book.State
import Domain.Shared.DateRange (mkDateRange)

import Domain.Evidence qualified as Evidence
import Domain.LegalRule qualified as LegalRule
import Domain.Period.FiscalYear qualified as Period
import Domain.Preservation qualified as Preservation
import Domain.Redaction qualified as Redaction
import Domain.Storage qualified as Storage
import Domain.Taxpayer qualified as Taxpayer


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


-- | 課税期間に記録された属性のそれぞれを、今の属性とした場合の事実（今の属性が先頭）。
contextsOfPeriod :: Taxpayer.TaxPeriodId -> BookState -> NonEmpty Preservation.PreservationContext
contextsOfPeriod period state = now :| map given (drop 1 history)
    where
        now = preservationContext state
        history = maybe [] (Taxpayer.profileHistory period) (Taxpayer.findTaxpayer (bookTaxpayer state))
        given record =
            now {
                Preservation.profileOf = \p ->
                    if p == period then Just (Taxpayer.recordedProfile record) else Preservation.profileOf now p
                }


storageContext :: BookState -> Storage.StorageContext
storageContext state =
    Storage.StorageContext {
        Storage.artifactOf = \e -> do
            artifact <- Evidence.originalArtifact <$> Evidence.findEvidence e (bookEvidence state)
            pure (Evidence.artifactId artifact, Evidence.artifactHash artifact)
        , Storage.isOriginalRedacted = (`Redaction.isRedacted` bookRedactions state)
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
