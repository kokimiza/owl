-- | 証憑・事実・明細・取込プロファイル・照合・保存義務の参照と表示形式（UX-015）。
module Application.Port.Resolve.Reference.Source
    ( resolveFact
    , resolveEvidence
    , resolveEvidenceLink
    , resolveWaiver
    , resolveFactLink
    , resolveObservation
    , resolveImport
    , resolveReconciliation
    , resolveObligation
    , resolveProfile
    , displayObservationIn
    , displayImportIn
    , displayProfile
    , displayReconciliationIn
    , displayObligationIn
    , displayFactIn
    , displayEvidenceIn
    , displayFactLinkIn
    , displayEvidenceLinkIn
    , displayWaiverIn
    , observationIds
    , importIds
    , reconciliationIds
    , factIds
    , evidenceIds
    , evidenceLinkIds
    , waiverIds
    , factLinkIds
    )
where

import Data.Char (isDigit)
import Data.Text (Text)
import Text.Read (readMaybe)

import Data.Text qualified as T

import Application.Port.Resolve.Error
import Application.Port.Resolve.Reference.Among
import Domain.Evidence
    ( EvidenceId
    , EvidenceState
    , LinkId
    , evidenceId
    , findAllEvidence
    , findAllLinks
    , findAllWaivers
    , linkId
    , waiverId
    )
import Domain.Fact (FactId, FactState, allFactLinks, allFacts, factId, factLinkId)
import Domain.Ingestion
    ( ImportId
    , IngestionState
    , ObservationId
    , ProfileRef (..)
    , allImports
    , allObservations
    , allProfiles
    , findLatestProfile
    , importId
    , observationId
    )
import Domain.Preservation (ObligationId, PreservationState, allObligations, obligationId)
import Domain.Reconciliation
    ( ReconciliationId
    , ReconciliationState
    , allReconciliations
    , reconciliationId
    )
import Domain.Shared.Id (Id, Kind (..))
import Domain.Shared.IdResolution (displayIdAmong)


resolveFact :: FactState -> Text -> Either [RequestError] FactId
resolveFact = resolveAmong . factIds


resolveEvidence :: EvidenceState -> Text -> Either [RequestError] EvidenceId
resolveEvidence = resolveAmong . evidenceIds


-- | 証憑の関連付け。経済的事実の間の関係とは別の集合から解決する。
resolveEvidenceLink :: EvidenceState -> Text -> Either [RequestError] LinkId
resolveEvidenceLink = resolveAmong . evidenceLinkIds


-- | 証憑不要・取得不能の宣言。
resolveWaiver :: EvidenceState -> Text -> Either [RequestError] LinkId
resolveWaiver = resolveAmong . waiverIds


-- | 経済的事実の間の関係。証憑の関連付けとは別の集合から解決する。
resolveFactLink :: FactState -> Text -> Either [RequestError] (Id 'KLink)
resolveFactLink = resolveAmong . factLinkIds


resolveObservation :: IngestionState -> Text -> Either [RequestError] ObservationId
resolveObservation = resolveAmong . observationIds


resolveImport :: IngestionState -> Text -> Either [RequestError] ImportId
resolveImport = resolveAmong . importIds


resolveReconciliation :: ReconciliationState -> Text -> Either [RequestError] ReconciliationId
resolveReconciliation = resolveAmong . reconciliationIds


resolveObligation :: PreservationState -> Text -> Either [RequestError] ObligationId
resolveObligation = resolveAmong . map obligationId . allObligations


{- | 取込プロファイルの版。@名前\@版@ で指定し、版を省くと最新の版を使う。
過去の取込が使った版は変わらない（FR-IMP-007）。
-}
resolveProfile :: IngestionState -> Text -> Either [RequestError] ProfileRef
resolveProfile ingestion text = case T.breakOnEnd "@" (T.strip text) of
    ("", name) -> latest name
    (stem, digits)
        | not (T.null digits) && T.all isDigit digits
        , Just n <- readMaybe (T.unpack digits) ->
            known (ProfileRef (T.dropEnd 1 stem) n)
        | otherwise -> Left [MalformedReference text]
    where
        profiles = allProfiles ingestion
        known ref
            | ref `elem` profiles = Right ref
            | otherwise = Left [UnknownReference text]
        latest name = maybe (Left [UnknownReference text]) Right (findLatestProfile name ingestion)


displayObservationIn :: IngestionState -> ObservationId -> Text
displayObservationIn = displayIdAmong . observationIds


displayImportIn :: IngestionState -> ImportId -> Text
displayImportIn = displayIdAmong . importIds


-- | 'resolveProfile' で解決できる @名前\@版@ の形。
displayProfile :: ProfileRef -> Text
displayProfile (ProfileRef name n) = name <> "@" <> T.show n


displayReconciliationIn :: ReconciliationState -> ReconciliationId -> Text
displayReconciliationIn = displayIdAmong . reconciliationIds


displayObligationIn :: PreservationState -> ObligationId -> Text
displayObligationIn = displayIdAmong . map obligationId . allObligations


displayFactIn :: FactState -> FactId -> Text
displayFactIn = displayIdAmong . factIds


displayEvidenceIn :: EvidenceState -> EvidenceId -> Text
displayEvidenceIn = displayIdAmong . evidenceIds


displayFactLinkIn :: FactState -> Id 'KLink -> Text
displayFactLinkIn = displayIdAmong . factLinkIds


displayEvidenceLinkIn :: EvidenceState -> LinkId -> Text
displayEvidenceLinkIn = displayIdAmong . evidenceLinkIds


displayWaiverIn :: EvidenceState -> LinkId -> Text
displayWaiverIn = displayIdAmong . waiverIds


observationIds :: IngestionState -> [ObservationId]
observationIds = map observationId . allObservations


importIds :: IngestionState -> [ImportId]
importIds = map importId . allImports


reconciliationIds :: ReconciliationState -> [ReconciliationId]
reconciliationIds = map reconciliationId . allReconciliations


factIds :: FactState -> [FactId]
factIds = map factId . allFacts


evidenceIds :: EvidenceState -> [EvidenceId]
evidenceIds = map evidenceId . findAllEvidence


evidenceLinkIds :: EvidenceState -> [LinkId]
evidenceLinkIds = map linkId . findAllLinks


waiverIds :: EvidenceState -> [LinkId]
waiverIds = map waiverId . findAllWaivers


factLinkIds :: FactState -> [Id 'KLink]
factLinkIds = map factLinkId . allFactLinks
