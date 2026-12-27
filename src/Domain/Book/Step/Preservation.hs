-- | 届いた法定保存の記録の、やり直し（eyrie の設計書 8.4「保存要件の評価」）。
module Domain.Book.Step.Preservation
    ( redecidePreservation
    )
where

import Data.Bifunctor (bimap)
import Data.Foldable (find, toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe, isJust)

import Domain.Book (BookError (..))
import Domain.Book.Context
import Domain.Book.State
import Domain.Book.Step.Writers
import Domain.Event
import Domain.LegalRule (LegalRuleRef (..), findAdoptedRule, ruleRef)
import Domain.Preservation
import Domain.Shared.DateRange (containsDay)
import Domain.Shared.Reason (Reason)
import Domain.Storage (VerificationResult (Passed), findLocationsOf, locationId)
import Domain.Taxpayer
    ( PeriodProfile (..)
    , ProfileRecord (..)
    , currentProfiles
    , findTaxpayer
    , profileHistory
    )

import Domain.Evidence qualified as Evidence


type Redecide = BookState -> Either [BookError] [DomainEvent]


{- | 保存の記録。@knewAll@ は、その前提を変えた記録を、書いた者がすべて知っていたか。

保存義務・その解除・運用の申告は、課税期間の属性から決まる。並行して属性が訂正されても断らないよう、記録された属性の
どれかで同じ記録になることを求める。
-}
redecidePreservation :: (Premise -> Bool) -> PreservationEvent -> [DomainEvent] -> Redecide
redecidePreservation knewAll event following = case event of
    EvidenceClassified e c -> asNow (ClassifyEvidence e (requestOf c))
    ObligationEstablished o ->
        underAnyProfile
            (const (Just (obligationPeriod o)))
            ( EstablishObligation
                (obligationId o)
                (obligationEvidence o)
                (obligationPeriod o)
                (obligationInput o)
            )
    RetentionRecalculated i record -> case recordedReason record of
        Just reason -> underAnyProfile (periodOf i) (RecalculateRetention i reason)
        Nothing -> const (Right [])
    ObligationReleased i reason day _ -> underAnyProfile (periodOf i) (ReleaseObligation i reason day)
    InspectionExported range e Passed -> case following of
        PreservationEvent (PreservationRecorded record) : _ ->
            asNow (RecordInspectionExport range e Passed record)
        _ -> const (Right [])
    -- 原本を確かめられなかった出力は、保存措置を伴わない
    InspectionExported _ e _ -> \state ->
        if isJust (Evidence.findEvidence e (bookEvidence state))
            then Right [PreservationEvent event]
            else Left [BookPreservationError (EvidenceNotFound e)]
    PreservationRecorded record -> asNow (RecordPreservation record)
    PracticeDeclared period declaration -> underAnyProfile (const (Just period)) (DeclarePractice period declaration)
    ComplianceAssessed a -> \state ->
        fromPreservation
            (receiveAssessment (preservationContext state) (premisesOf a state) a (bookPreservation state))
    where
        fromPreservation = bimap (map BookPreservationError) (map PreservationEvent)
        asNow command state = fromPreservation (decide (preservationContext state) command (bookPreservation state))
        periodOf i state = obligationPeriod <$> findObligation i (bookPreservation state)
        underAnyProfile period command state =
            let
                again context = fromPreservation (decide context command (bookPreservation state))
                now :| earlier = again <$> maybe (pure (preservationContext state)) (`contextsOfPeriod` state) (period state)
            in
                fromMaybe now (find (== Right [PreservationEvent event]) (now : earlier))
        premisesOf a state
            | all knewAll (premisesFor (complianceEvidence a) state) = AllKnown
            | otherwise = ChangedBeside \ref@(LegalRuleRef i v _) ->
                (ruleRef <$> findAdoptedRule i v (bookLegalRules state)) == Just ref


requestOf :: Classification -> Maybe (PreservationProfile, Reason)
requestOf c = case classificationBasis c of
    DerivedFromAcquisition _ -> Nothing
    ClassifiedByUser reason -> Just (classifiedProfile c, reason)


-- | 証憑の評価の前提。
premisesFor :: Evidence.EvidenceId -> BookState -> [Premise]
premisesFor e state =
    OfEvidence e
        : OfRedaction e
        : map (OfLocation . locationId) (findLocationsOf e (bookStorage state))
            <> map (OfObligation . obligationId) (findObligationsOf e (bookPreservation state))
            <> [ OfPeriod period
               | Just facts <- [evidenceFacts context e]
               , taxpayer <- toList (findTaxpayer (bookTaxpayer state))
               , period <- map profilePeriod (currentProfiles taxpayer)
               , -- 今は含まなくても、訂正の前に含んでいた課税期間は、書いた人の前提でありうる
               any (coversDay (factAcquiredOn facts) . recordedProfile) (profileHistory period taxpayer)
               ]
    where
        context = preservationContext state
        coversDay day profile = containsDay (profileRange profile) day
