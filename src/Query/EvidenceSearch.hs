-- | 確認した記載事項だけで検索する。未確認の値で欠落を補わない。
module Query.EvidenceSearch
    ( Search (..)
    , EvidenceSearchView (..)
    , projectEvidence
    , projectAll
    , matches
    , changedEvidence
    , searchBasis
    )
where

import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.Clock (utctDay)

import Data.Text qualified as T

import Domain.Book (BookState, bookEvidence, bookPreservation, bookTaxpayer)
import Domain.Event (DomainEvent (..))
import Domain.Shared.Money (minor)

import Domain.Evidence qualified as E
import Domain.Preservation qualified as P
import Domain.Taxpayer qualified as Tax


data Search = Search {
    fromDay :: Maybe Day
    , toDay :: Maybe Day
    , minimumAmount :: Maybe Integer
    , maximumAmount :: Maybe Integer
    , party :: Maybe Text
    }
    deriving stock (Eq, Show)


data EvidenceSearchView = EvidenceSearchView {
    original :: E.Evidence
    , transactionDay :: Maybe Day
    , amount :: Maybe Integer
    , counterparty :: Maybe Text
    }
    deriving stock (Eq, Show)


projectEvidence :: BookState -> E.Evidence -> Maybe EvidenceSearchView
projectEvidence state e
    | profile == P.ElectronicTransactionPreservation =
        Just
            ( EvidenceSearchView
                e
                (confirmed E.dfTransactionDate)
                (minor <$> confirmed E.dfAmount)
                (confirmed E.dfCounterpartyName)
            )
    | otherwise = Nothing
    where
        profile =
            maybe
                (P.classify (E.acquisitionMethod (E.artifactAcquisition (E.originalArtifact e))))
                P.classifiedProfile
                (P.findClassification (E.evidenceId e) (bookPreservation state))
        confirmed :: (E.DocumentFields -> Maybe a) -> Maybe a
        confirmed field = case E.readField field e of
            E.ConfirmedValue value -> Just value
            _ -> Nothing


projectAll :: BookState -> [EvidenceSearchView]
projectAll state = mapMaybe (projectEvidence state) (E.findAllEvidence (bookEvidence state))


matches :: Search -> EvidenceSearchView -> Bool
matches (Search start end low high name) row =
    within start end (transactionDay row)
        && within low high (amount row)
        && all (\needle -> any (T.isInfixOf (T.toCaseFold needle) . T.toCaseFold) (counterparty row)) name
    where
        within Nothing Nothing _ = True
        within lo hi value = any (\x -> all (<= x) lo && all (>= x) hi) value


changedEvidence :: DomainEvent -> Maybe E.EvidenceId
changedEvidence = \case
    EvidenceEvent (E.EvidenceAcquired e) -> Just (E.evidenceId e)
    EvidenceEvent (E.DocumentFieldsConfirmed e _) -> Just e
    PreservationEvent (P.EvidenceClassified e _) -> Just e
    _ -> Nothing


-- | 申告と過去の評価は別々に示す。索引の有無を根拠に判定しない。
searchBasis
    :: BookState -> E.Evidence -> (Maybe P.PracticeDeclaration, Maybe P.ComplianceAssessment)
searchBasis state e = (declaration, listToMaybe (P.findAssessmentsOf (E.evidenceId e) preservation))
    where
        preservation = bookPreservation state
        declaration = do
            taxpayer <- Tax.findTaxpayer (bookTaxpayer state)
            profile <-
                Tax.findProfileOn (utctDay (E.acquiredAt (E.artifactAcquisition (E.originalArtifact e)))) taxpayer
            P.findDeclaration (Tax.profilePeriod profile) preservation
