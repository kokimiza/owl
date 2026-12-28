-- | 確認した記載事項だけで検索する。未確認の値で欠落を補わない。
module Query.EvidenceSearch
    ( Search (..)
    , EvidenceSearchView (..)
    , projectEvidence
    , projectAll
    , profileOf
    , searchEvidence
    , searchBasis
    )
where

import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.Clock (utctDay)

import Data.Text qualified as T

import Domain.Book (BookState, bookEvidence, bookPreservation, bookTaxpayer)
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
    | P.requiresSearch profile =
        Just
            ( EvidenceSearchView
                e
                (confirmed E.dfTransactionDate)
                (minor <$> confirmed E.dfAmount)
                (confirmed E.dfCounterpartyName)
            )
    | otherwise = Nothing
    where
        profile = profileOf state e
        confirmed :: (E.DocumentFields -> Maybe a) -> Maybe a
        confirmed field = case E.readField field e of
            E.ConfirmedValue value -> Just value
            _ -> Nothing


-- | 保存区分。分類の記録がなければ、取得の方法から求める。
profileOf :: BookState -> E.Evidence -> P.PreservationProfile
profileOf state e =
    maybe
        (P.classify (E.acquisitionMethod (E.artifactAcquisition (E.originalArtifact e))))
        P.classifiedProfile
        (P.findClassification (E.evidenceId e) (bookPreservation state))


projectAll :: BookState -> [EvidenceSearchView]
projectAll state = mapMaybe (projectEvidence state) (E.findAllEvidence (bookEvidence state))


{- | 条件に合う、検索が要る保存区分の証憑（電子取引データとスキャナ保存）。帳簿の状態のすべてを調べる（証憑 1 万件で 0.004 秒以内。設計書 12.4）。索引を持たないので、
古い索引で漏らすことがない。
-}
searchEvidence :: Search -> BookState -> [E.EvidenceId]
searchEvidence criteria state = [E.evidenceId (original row) | row <- projectAll state, matches criteria row]


matches :: Search -> EvidenceSearchView -> Bool
matches (Search start end low high name) row =
    within start end (transactionDay row)
        && within low high (amount row)
        && all (\needle -> any (T.isInfixOf (T.toCaseFold needle) . T.toCaseFold) (counterparty row)) name
    where
        within Nothing Nothing _ = True
        within lo hi value = any (\x -> all (<= x) lo && all (>= x) hi) value


-- | 申告と過去の評価は別々に示す。検索できることを根拠に判定しない。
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
