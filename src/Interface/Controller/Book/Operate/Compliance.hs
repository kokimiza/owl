-- | 法定保存の操作と、実行するユースケース・応答から示す識別子（設計書 11.2）。
module Interface.Controller.Book.Operate.Compliance (complianceWrite) where

import Data.Foldable (toList)

import Data.Text qualified as T

import Application.Command.Compliance.ClassifyEvidence (classifyEvidence)
import Application.Command.Compliance.DeclarePractice (declarePractice)
import Application.Command.Compliance.EstablishObligation (establishObligation)
import Application.Command.Compliance.ReassessCompliance (reassessCompliance)
import Application.Command.Compliance.RecalculateRetention (recalculateRetention)
import Application.Command.Compliance.RecordPreservation (recordPreservation)
import Application.Command.Compliance.ReleaseObligation (releaseObligation)
import Application.Port.Compliance.ClassifyEvidence (ClassifyEvidenceResponse (..))
import Application.Port.Compliance.DeclarePractice (DeclarePracticeResponse (..))
import Application.Port.Compliance.EstablishObligation (EstablishObligationResponse (..))
import Application.Port.Compliance.ReassessCompliance (ReassessComplianceResponse (..))
import Application.Port.Compliance.RecalculateRetention (RecalculateRetentionResponse (..))
import Application.Port.Compliance.RecordPreservation (RecordPreservationResponse (..))
import Application.Port.Compliance.ReleaseObligation (ReleaseObligationResponse (..))
import Interface.Catalog.Cli.Operation (Done (..))
import Interface.Catalog.Cli.Originals (complianceText)
import Interface.Catalog.Language (Language)
import Interface.Cli.Operation.Type.Compliance
import Interface.Controller.Book.Operate.Write
import Interface.Presenter.Book.Listing (presentRetention)
import Query.PreservationView (RetentionRow (..))


complianceWrite :: Language -> ComplianceOperation -> Write
complianceWrite lang = \case
    ReassessComplianceOp r ->
        Write
            (with reassessCompliance r)
            ComplianceReassessed
            (map fst . responseReassessed)
            (\_ x -> [T.unwords [i, complianceText lang result] | (i, result) <- responseReassessed x])
    ClassifyEvidenceOp r ->
        Write (with classifyEvidence r) EvidenceClassified (pure . responseClassified) none
    EstablishObligationOp r ->
        Write
            (with establishObligation r)
            ObligationEstablished
            (pure . responseObligation)
            (\state x -> retentionOfObligation state (responseRetention x))
    RecalculateRetentionOp r ->
        Write
            (with recalculateRetention r)
            RetentionRecalculated
            (pure . responseRecalculated)
            (\state x -> retentionOfObligation state (responseNewRetention x))
    ReleaseObligationOp r ->
        Write (with releaseObligation r) ObligationReleased (pure . responseReleased) none
    RecordPreservationOp r ->
        Write (with recordPreservation r) PreservationMeasured (pure . responsePreserved) none
    DeclarePracticeOp r ->
        Write (with declarePractice r) PracticeDeclared (pure . responseDeclaredPeriod) none
    where
        retentionOfObligation state = presentRetention lang state . map (uncurry RetentionRow) . toList
