-- | 納税者・法定保存・保存先・税務・例外的な削除の Tx。
module Support.History.Compliance
    ( complianceSteps
    )
where

import Control.Monad (void)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), nominalDay, secondsToDiffTime)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Application.Command.Actor.Manage (registerActor)
import Application.Command.Compliance.RecordInspectionExport (recordInspectionExport)
import Application.Command.Env (CommandEnv (..))
import Application.Command.Error (AppError (..), requested)
import Application.Command.Run (commitCommands)
import Application.Port.Compliance.RecordInspectionExport (InspectionRequest (..))
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (resolveContract, resolveCounterparty, resolveEvidence)
import Domain.Actor.Approval (ActorClaim (Registered))
import Domain.Actor.Registry (ActorRole (Owner))
import Domain.Book
    ( BookCommand
        ( Redact
        , WriteAgent
        , WriteLegalRules
        , WriteLifecycle
        , WritePreservation
        , WriteProductionProject
        , WriteRoyalty
        , WriteStorage
        , WriteTax
        , WriteTaxReturn
        , WriteTaxpayer
        )
    , bookContracts
    , bookCounterparties
    , bookEvidence
    , bookTransactionIds
    )
import Domain.LegalRule (LegalRule (..), LegalRuleCommand (..))
import Domain.Period.FiscalYear (FiscalYearId (..))
import Domain.Shared.Actor (Actor (User), declaredUser)
import Domain.Shared.DateRange (mkDateRange)
import Domain.Shared.Money (Currency (JPY), Money (..))
import Domain.Shared.Ref (EntityRef (..))
import Domain.Taxpayer (PeriodProfile (..))
import Support.History.Recorder
import Support.Rules (bundledRule, bundledRules)
import Support.TaxpayerFixtures (individualProfile)

import Domain.AgentActor qualified as AgentActor
import Domain.EntityLifecycle qualified as Lifecycle
import Domain.Evidence qualified as Evidence
import Domain.Preservation qualified as Preservation
import Domain.ProductionProject qualified as ProductionProject
import Domain.Redaction qualified as Redaction
import Domain.Royalty qualified as Royalty
import Domain.Storage qualified as Storage
import Domain.Tax qualified as Tax
import Domain.Tax.Registration qualified as Registration
import Domain.TaxReturn qualified as TaxReturn
import Domain.Taxpayer qualified as Taxpayer


complianceSteps :: Recorder -> Text -> Text -> Text -> IO ()
complianceSteps r supplier lease reissued = do
    -- 納税者・法定保存・保存先・税務・例外的な削除（ユースケースはまだないので、ドメインのコマンドを直接使う）
    jp <- bundledRules
    profile <- individualProfile 2027
    twoTenths <- bundledRule "consumption-tax.special-two-tenths" 1
    exempt <- reasonOf "免税事業者に訂正"
    profileCorrected <- reasonOf "属性の訂正"
    nonTaxable <- reasonOf "非課税に訂正"
    expired <- reasonOf "保存期間の経過"
    let
        period = profilePeriod profile
        obligation = mkId 9002
        storage = mkId 9003
        location = mkId 9004
        on d = UTCTime d (secondsToDiffTime 36000)
        withEvidence k s = do
            i <- requested (resolved (resolveEvidence (bookEvidence s) reissued))
            artifact <-
                maybe
                    (Left (Rejected []))
                    (Right . Evidence.originalArtifact)
                    (Evidence.findEvidence i (bookEvidence s))
            pure (k i artifact :| [])
        withContract k s = do
            i <- requested (resolved (resolveContract (bookContracts s) lease))
            pure (k i :| [])
        taxInput i =
            Tax.TaxAssessmentInput
                (RefEvidence i)
                period
                [i]
                Tax.Taxable
                (Just (1 / 10))
                (Just (Money JPY 100000))
                (Just (Money JPY 10000))
                (ruleId twoTenths)
                Nothing
                Nothing
                Nothing
                Nothing
                Nothing
    inBook r "adopt bundled rules" \_ -> pure (WriteLegalRules (AdoptRuleSet jp) :| [])
    inBook r "register taxpayer" \_ ->
        pure
            ( WriteTaxpayer
                (Taxpayer.RegisterTaxpayer (mkId 9001) (Taxpayer.TaxpayerInput "山田太郎" (Just "山田商店") Taxpayer.JP))
                :| []
            )
    inBook r "record period profile" \_ -> pure (WriteTaxpayer (Taxpayer.RecordPeriodProfile profile) :| [])
    inBook r "select consumption tax method" \_ ->
        pure
            ( WriteTaxpayer
                ( Taxpayer.SelectConsumptionTaxMethod
                    period
                    (Taxpayer.MethodSelection Taxpayer.GeneralTaxation Map.empty Nothing Nothing)
                )
                :| []
            )
    agentReason <- reasonOf "運用の見直し"
    human <- commit r "register actor" \e st -> registerActor e st "山田太郎" Owner
    let
        -- 承認・却下した人は、記録の主体と同じでなければならない
        decidedByHuman label command =
            void $ commit r label \e s ->
                commitCommands e {envActor = User (Registered human)} s (WriteAgent command :| [])
    inBook r "register agent" \_ ->
        pure
            ( WriteAgent
                ( AgentActor.RegisterAgent
                    (mkId 9101)
                    (AgentActor.AgentInput "モロ" human [AgentActor.DraftJournal] Nothing)
                )
                :| []
            )
    inBook r "agent drafts" \_ ->
        pure
            ( WriteAgent
                ( AgentActor.DraftByAgent
                    (mkId 9102)
                    (mkId 9101)
                    AgentActor.DraftJournal
                    (fromGregorian 2027 3 1)
                    "仕訳の下書き"
                )
                :| []
            )
    decidedByHuman
        "approve agent draft"
        (AgentActor.ApproveAgentDraft (mkId 9102) human (fromGregorian 2027 3 2))
    inBook r "agent drafts again" \_ ->
        pure
            ( WriteAgent
                ( AgentActor.DraftByAgent
                    (mkId 9103)
                    (mkId 9101)
                    AgentActor.DraftJournal
                    (fromGregorian 2027 3 3)
                    "別の下書き"
                )
                :| []
            )
    decidedByHuman "reject agent draft" (AgentActor.RejectAgentDraft (mkId 9103) human agentReason)
    inBook r "suspend agent" \_ ->
        pure (WriteAgent (AgentActor.SuspendAgent (mkId 9101) agentReason) :| [])
    inBook r "revoke agent" \_ ->
        pure (WriteAgent (AgentActor.RevokeAgent (mkId 9101) agentReason) :| [])
    inBook r "record tax return" \_ ->
        pure
            ( WriteTaxReturn
                ( TaxReturn.RecordTaxReturn
                    (mkId 9201)
                    ( TaxReturn.TaxReturnInput
                        TaxReturn.InitialReturn
                        TaxReturn.IncomeTax
                        period
                        (fromGregorian 2028 3 10)
                        Nothing
                        Nothing
                        Nothing
                        [ TaxReturn.FilingDifference
                            "事業所得"
                            (Money JPY 1000000)
                            (Money JPY 980000)
                            Nothing
                        ]
                    )
                )
                :| []
            )
    inBook r "record a wrong tax return" \_ ->
        pure
            ( WriteTaxReturn
                ( TaxReturn.RecordTaxReturn
                    (mkId 9202)
                    ( TaxReturn.TaxReturnInput
                        TaxReturn.InitialReturn
                        TaxReturn.ConsumptionTax
                        period
                        (fromGregorian 2028 3 1)
                        Nothing
                        Nothing
                        Nothing
                        []
                    )
                )
                :| []
            )
    inBook r "withdraw the wrong tax return" \_ ->
        pure (WriteTaxReturn (TaxReturn.WithdrawTaxReturn (mkId 9202) agentReason) :| [])
    inBook r "register production project" \_ ->
        pure
            ( WriteProductionProject
                ( ProductionProject.RegisterProductionProject
                    (mkId 9301)
                    (ProductionProject.ProductionProjectInput "制作物" (fromGregorian 2027 1 1))
                )
                :| []
            )
    inBook r "record production cost" \_ ->
        pure
            ( WriteProductionProject
                ( ProductionProject.RecordProductionCost
                    (mkId 9301)
                    (fromGregorian 2027 2 1)
                    (Money JPY 50000)
                    "機材"
                )
                :| []
            )
    inBook r "complete production project" \_ ->
        pure
            ( WriteProductionProject
                (ProductionProject.CompleteProductionProject (mkId 9301) (fromGregorian 2027 6 1))
                :| []
            )
    inBook r "release production project" \_ ->
        pure
            ( WriteProductionProject
                (ProductionProject.ReleaseProductionProject (mkId 9301) (fromGregorian 2027 7 1))
                :| []
            )
    inBook r "register abandoned project" \_ ->
        pure
            ( WriteProductionProject
                ( ProductionProject.RegisterProductionProject
                    (mkId 9302)
                    (ProductionProject.ProductionProjectInput "中止した制作物" (fromGregorian 2027 1 1))
                )
                :| []
            )
    inBook r "abandon production project" \_ ->
        pure
            ( WriteProductionProject
                ( ProductionProject.AbandonProductionProject
                    (mkId 9302)
                    (fromGregorian 2027 3 1)
                    "回収可能性なしと評価"
                )
                :| []
            )
    inBook r "record royalty estimate" $ withContract \contract ->
        ( WriteRoyalty
            ( Royalty.RecordRoyaltyEstimate
                (mkId 9401)
                ( Royalty.RoyaltyEstimateInput
                    contract
                    (fromGregorian 2027 4 1)
                    (fromGregorian 2027 6 30)
                    Royalty.ExpectedValue
                    (Money JPY 100000)
                    (Just (Money JPY 60000))
                    (Just "戻入の可能性を排除できない")
                    "契約の料率と販売見込み"
                    (fromGregorian 2027 4 15)
                )
            )
        )
    inBook r "record royalty report" $ withContract \contract ->
        ( WriteRoyalty
            ( Royalty.RecordRoyaltyReport
                (mkId 9402)
                ( Royalty.RoyaltyReportInput
                    contract
                    (fromGregorian 2027 4 1)
                    (fromGregorian 2027 6 30)
                    (Money JPY 75000)
                    (fromGregorian 2027 7 20)
                    "ライセンシーの四半期報告"
                )
            )
        )
    inBook r "record fiscal year change" \_ ->
        pure
            ( WriteLifecycle
                ( Lifecycle.RecordFiscalYearChange
                    (mkId 9501)
                    ( Lifecycle.FiscalYearChangeInput
                        (FiscalYearId "FY2028")
                        (fromGregorian 2027 12 15)
                        "決算期を変更する"
                    )
                )
                :| []
            )
    inBook r "record closure" \_ ->
        pure
            ( WriteLifecycle
                ( Lifecycle.RecordClosure
                    (mkId 9502)
                    ( Lifecycle.ClosureInput
                        Lifecycle.BusinessClosure
                        (fromGregorian 2030 12 31)
                        "制作活動を終了する"
                    )
                )
                :| []
            )
    inBook r "record going concern assessment" \_ ->
        pure
            ( WriteLifecycle
                ( Lifecycle.RecordGoingConcernAssessment
                    (mkId 9503)
                    ( Lifecycle.GoingConcernAssessmentInput
                        (fromGregorian 2027 12 31)
                        "2027年"
                        Lifecycle.MaterialUncertainty
                        "収益がなく制作費の支出が続いている"
                        (Just "受注活動と支出の見直しを行う")
                        "本人"
                    )
                )
                :| []
            )
    inBook r "classify evidence" $ withEvidence \i _ -> WritePreservation (Preservation.ClassifyEvidence i Nothing)
    inBook r "establish obligation" $ withEvidence \i _ ->
        WritePreservation
            ( Preservation.EstablishObligation
                obligation
                i
                period
                ( Preservation.ObligationInput
                    Preservation.OtherDocuments
                    (Just (fromGregorian 2027 3 1))
                    (Just True)
                    Nothing
                )
            )
    inBook r "correct period profile" \_ ->
        pure
            ( WriteTaxpayer
                (Taxpayer.CorrectPeriodProfile profile {profileConsumptionTax = Taxpayer.ExemptBusiness} exempt)
                :| []
            )
    inBook r "recalculate retention" \_ -> pure (WritePreservation (Preservation.RecalculateRetention obligation profileCorrected) :| [])
    inBook r "declare practice" \_ ->
        pure
            ( WritePreservation
                ( Preservation.DeclarePractice
                    period
                    (Preservation.PracticeDeclaration Preservation.SalesThresholdExemption Map.empty)
                )
                :| []
            )
    identity <- maybe (fail "storage identity") pure (Storage.mkStorageIdentity "volume:0f3c-55aa")
    inBook r "register storage" \_ ->
        pure
            ( WriteStorage
                ( Storage.RegisterStorage
                    storage
                    ( Storage.StorageInput
                        Storage.ExternalDisk
                        identity
                        (Set.fromList [Storage.ReadObject, Storage.VerifyObject])
                        []
                    )
                )
                :| []
            )
    inBook r "register location" $ withEvidence \i artifact ->
        WriteStorage
            ( Storage.RegisterLocation
                location
                ( Storage.LocationInput
                    i
                    (Evidence.artifactId artifact)
                    storage
                    (Storage.SealedLocator "sealed:00")
                    "山田"
                    1
                )
                (on (fromGregorian 2027 3 2))
            )
    inBook r "verify original" $ withEvidence \_ artifact ->
        WriteStorage
            ( Storage.RecordVerification
                ( Storage.Verification
                    (mkId 9005)
                    location
                    Storage.ContentHashVerified
                    (on (fromGregorian 2027 3 3))
                    (declaredUser "owner")
                    "sha256"
                    (Just (Evidence.artifactHash artifact))
                    (Just (Evidence.artifactHash artifact))
                    Storage.Passed
                )
            )
    inBook r "observe location" \_ ->
        pure
            ( WriteStorage (Storage.RecordAvailability location Storage.Online (on (fromGregorian 2027 3 4)))
                :| []
            )
    inBook r "record preservation" $ withEvidence \i _ ->
        WritePreservation
            ( Preservation.RecordPreservation
                ( Preservation.PreservationRecord
                    (mkId 9006)
                    i
                    (Just obligation)
                    (Preservation.TamperPrevention Preservation.TimestampReceived)
                    (on (fromGregorian 2027 3 4))
                    (declaredUser "owner")
                    "受領時のタイムスタンプ"
                    (Just location)
                )
            )
    inBook r "assess compliance" $ withEvidence \i _ ->
        WritePreservation
            (Preservation.AssessCompliance (mkId 9007) i (on (fromGregorian 2027 3 5)) (30 * nominalDay) Nothing)
    scope <-
        maybe
            (fail "inspection period")
            pure
            (mkDateRange (fromGregorian 2027 3 1) (fromGregorian 2027 3 31))
    _ <- commit r "inspection export" \env state -> do
        i <- requested (resolved (resolveEvidence (bookEvidence state) reissued))
        recordInspectionExport env state (InspectionRequest scope ((i, Storage.Passed) :| []))
    inBook r "assess tax" $ withEvidence \i _ -> WriteTax (Tax.AssessTax (mkId 9008) (taxInput i) (on (fromGregorian 2027 3 5)))
    inBook r "check registration" \state -> do
        counterparty <- requested (resolved (resolveCounterparty (bookCounterparties state) supplier))
        pure
            ( WriteTax
                ( Tax.CheckRegistration
                    Registration.RegistrationCheck {
                        Registration.checkId = mkId 9010
                        , Registration.checkCounterparty = counterparty
                        , Registration.checkNumber = "T1234567890123"
                        , Registration.checkFormatValid = False
                        , Registration.checkStatus =
                            Registration.RegistrationActive (fromGregorian 2023 10 1) Nothing
                        , Registration.checkCheckedAt = on (fromGregorian 2027 3 5)
                        , Registration.checkSource = "適格請求書発行事業者公表サイト"
                        }
                )
                :| []
            )
    inBook r "reassess tax" $ withEvidence \i _ ->
        WriteTax
            ( Tax.ReassessTax
                (mkId 9009)
                (mkId 9008)
                (taxInput i) {Tax.taxCategory = Tax.NonTaxable, Tax.taxRate = Nothing, Tax.taxAmount = Nothing}
                (on (fromGregorian 2027 3 6))
                nonTaxable
            )
    inBook r "release obligation" \_ ->
        pure
            (WritePreservation (Preservation.ReleaseObligation obligation expired (fromGregorian 2040 1 1)) :| [])
    inBook r "redact values" \state ->
        pure
            ( Redact
                ( Redaction.RedactValues
                    ( Redaction.RedactableValue
                        (maybe (mkId 1) id (listToMaybe (bookTransactionIds state)))
                        0
                        0
                        "liMemo"
                        (fromGregorian 2027 1 1)
                        []
                        :| []
                    )
                    expired
                    (fromGregorian 2040 1 1)
                )
                :| []
            )
    inBook r "redact original" $ withEvidence \i _ -> Redact (Redaction.RedactOriginal i expired (fromGregorian 2040 1 1))
