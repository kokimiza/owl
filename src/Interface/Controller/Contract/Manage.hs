{- | 契約台帳の入口（@owl contract@、設計書 6.26, FR-CTR-001〜004）。

帳簿を開き、一覧・詳細は読み取りモデルで示し、登録・変更・解約・
証憑の紐付けはユースケースに任せる。業務規則は持たない。
-}
module Interface.Controller.Contract.Manage
    ( runContracts
    )
where

import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Time.LocalTime (getZonedTime, localDay, zonedTimeToLocalTime)
import Data.UUID.Types (UUID)

import Data.Text qualified as T

import Application.Command.Contract.AccrueInterest (accrueInterest)
import Application.Command.Contract.AgreeTerms (agreeTerms)
import Application.Command.Contract.AmendTerms (amendTerms)
import Application.Command.Contract.ApportionAmount (apportionAmount)
import Application.Command.Contract.ChangeContract (changeContract)
import Application.Command.Contract.EndApportionment (endApportionment)
import Application.Command.Contract.LinkContractEvidence (linkContractEvidence)
import Application.Command.Contract.MatchPayment (matchPayment)
import Application.Command.Contract.RecordPrepayment (recordPrepayment)
import Application.Command.Contract.RegisterContract (registerContract)
import Application.Command.Contract.RetractApportionment (retractApportionment)
import Application.Command.Contract.SettlePayment (settlePayment)
import Application.Command.Contract.StateCounterpartySchedule (stateCounterpartySchedule)
import Application.Command.Contract.TerminateContract (terminateContract)
import Application.Command.Contract.UnlinkContractEvidence (unlinkContractEvidence)
import Application.Command.Contract.UnmatchPayment (unmatchPayment)
import Application.Command.Contract.WithdrawCounterpartySchedule (withdrawCounterpartySchedule)
import Application.Command.Env (CommandEnv, Committed (..))
import Application.Command.Error (AppError)
import Application.Port.Contract.AccrueInterest (responseAccrualEntry, responseAccruedContract)
import Application.Port.Contract.AgreeTerms (responseAgreedContract)
import Application.Port.Contract.AmendTerms (responseAmendedContract)
import Application.Port.Contract.ApportionAmount
    ( responseApportionedContract
    , responseApportionment
    )
import Application.Port.Contract.ChangeContract
    ( ChangeContractRequest (..)
    , responseChangedContract
    )
import Application.Port.Contract.EndApportionment
    ( responseEndedApportionment
    , responseEndedContract
    )
import Application.Port.Contract.LinkContractEvidence
    ( LinkContractEvidenceRequest (..)
    , responseLinkedContract
    )
import Application.Port.Contract.MatchPayment (responseMatchedContract)
import Application.Port.Contract.RecordPrepayment (responsePrepaidContract)
import Application.Port.Contract.RegisterContract (RegisterContractRequest (..), responseContract)
import Application.Port.Contract.RetractApportionment
    ( responseRetractedApportionment
    , responseRetractedContract
    )
import Application.Port.Contract.SettlePayment (responseSettledContract, responseSettlingEntry)
import Application.Port.Contract.StateCounterpartySchedule
    ( StateCounterpartyScheduleRequest (..)
    , responseStatedContract
    , responseStatedSchedule
    )
import Application.Port.Contract.TerminateContract
    ( TerminateContractRequest (..)
    , responseTerminatedContract
    )
import Application.Port.Contract.UnlinkContractEvidence
    ( UnlinkContractEvidenceRequest (..)
    , responseUnlinkedContract
    )
import Application.Port.Contract.UnmatchPayment (responseUnmatchedContract)
import Application.Port.Contract.WithdrawCounterpartySchedule (responseWithdrawnContract)
import Application.Port.Resolve.Reference (resolveContract)
import Domain.Book
    ( BookState
    , bookContracts
    )
import Domain.Contract (contractId)
import Domain.Contract.Apportionment (apportionmentNumber)
import Infrastructure.OpenBook
import Interface.Catalog.Cli.Contract
import Interface.Catalog.Contract.Apportionment (tellEndRecorded, tellRecorded, tellRetractRecorded)
import Interface.Catalog.Contract.Schedule (sayTriedOnly)
import Interface.Catalog.Language (Language)
import Interface.Cli (ContractAction (..), Subject)
import Interface.Cli.Apportionment (ApportionmentAction (..))
import Interface.Cli.Loan (Attempt (..), LoanAction (..))
import Interface.Controller.Sandbox.Working (framed)
import Interface.Controller.Subject (openAs)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Contract.Apportionment (presentApportionment)
import Interface.Presenter.Contract.List (presentContractRow, presentContracts)
import Interface.Presenter.Contract.Schedule (presentComingPayments, warningTexts)
import Interface.Presenter.Failure (labelsFor, presentFailure)
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Query.ApportionmentView (ApportionmentView (..), apportionmentViews)
import Query.ContractView (contractView, rowContract)
import Query.ScheduleView (scheduleViews, viewContract)


runContracts :: Language -> Subject -> KeyStore -> UUID -> FilePath -> ContractAction -> IO Outcome
runContracts lang subject keys peer root action =
    openAs lang subject keys peer root >>= \case
        Left outcome -> pure outcome
        Right book
            | isNothing (openedRepository book) ->
                pure (Outcome (Notice Failed [noBookText lang]) 4)
            | otherwise -> framed lang book (run lang book action)


run :: Language -> OpenBook -> ContractAction -> IO Outcome
run lang book = \case
    ListContractsAction -> do
        today <- localDay . zonedTimeToLocalTime <$> getZonedTime
        pure (success (presentContracts lang today state))
    ShowContractAction shown -> do
        today <- localDay . zonedTimeToLocalTime <$> getZonedTime
        pure $ case resolveContract (bookContracts state) shown of
            Left _ -> Outcome (Notice Failed [notFoundText lang shown]) 2
            Right cid -> case filter ((== cid) . contractId . rowContract) (contractView state) of
                row : _ -> success (presentContractRow lang today state row)
                [] -> Outcome (Notice Failed [notFoundText lang shown]) 2
    AddContractAction content ->
        write (\env s -> registerContract env s (RegisterContractRequest content)) $
            \response -> [addedText lang (responseContract response)]
    ChangeContractAction shown content reason ->
        write
            (\env s -> changeContract env s (ChangeContractRequest shown content reason))
            (\response -> [changedText lang (responseChangedContract response)])
    TerminateContractAction shown on reason ->
        write
            (\env s -> terminateContract env s (TerminateContractRequest shown on reason))
            (\response -> [terminatedText lang (responseTerminatedContract response)])
    LinkContractEvidenceAction shown evidence reason ->
        write
            (\env s -> linkContractEvidence env s (LinkContractEvidenceRequest shown evidence reason))
            (\response -> [linkedText lang (responseLinkedContract response)])
    UnlinkContractEvidenceAction shown evidence reason ->
        write
            (\env s -> unlinkContractEvidence env s (UnlinkContractEvidenceRequest shown evidence reason))
            (\response -> [unlinkedText lang (responseUnlinkedContract response)])
    LoanTermsAction attempt action -> case action of
        AgreeTermsAction request ->
            onLoan attempt (\env s -> agreeTerms env s request) (termsAgreedText lang) responseAgreedContract
        AmendTermsAction request ->
            onLoan attempt (\env s -> amendTerms env s request) (termsAmendedText lang) responseAmendedContract
        RecordPrepaymentAction request ->
            onLoan attempt (\env s -> recordPrepayment env s request) (prepaidText lang) responsePrepaidContract
        SettlePaymentAction request ->
            onLoanWith
                attempt
                (\env s -> settlePayment env s request)
                (settledText lang . responseSettlingEntry)
                responseSettledContract
        MatchPaymentAction request ->
            onLoan attempt (\env s -> matchPayment env s request) (matchedText lang) responseMatchedContract
        UnmatchPaymentAction request ->
            onLoan
                attempt
                (\env s -> unmatchPayment env s request)
                (unmatchedText lang)
                responseUnmatchedContract
        AccrueInterestAction request ->
            onLoanWith
                attempt
                (\env s -> accrueInterest env s request)
                (accruedText lang . responseAccrualEntry)
                responseAccruedContract
        StateScheduleAction contract evidence madeOn file ->
            loadStatedSchedule file >>= \case
                Left problem -> pure (Outcome (Notice Failed [scheduleFileText lang problem]) 1)
                Right payments ->
                    onLoanWith
                        attempt
                        ( \env s ->
                            stateCounterpartySchedule env s $
                                StateCounterpartyScheduleRequest contract evidence madeOn payments
                        )
                        (scheduleStatedText lang . responseStatedSchedule)
                        responseStatedContract
        WithdrawScheduleAction request ->
            onLoan
                attempt
                (\env s -> withdrawCounterpartySchedule env s request)
                (scheduleWithdrawnText lang)
                responseWithdrawnContract
    ApportionmentTermsAction attempt action -> case action of
        ApportionAmountAction request ->
            onApportionment attempt (\env s -> apportionAmount env s request) tellRecorded \r ->
                (responseApportionedContract r, responseApportionment r)
        EndApportionmentAction request ->
            onApportionment attempt (\env s -> endApportionment env s request) tellEndRecorded \r ->
                (responseEndedContract r, responseEndedApportionment r)
        RetractApportionmentAction request ->
            onApportionment attempt (\env s -> retractApportionment env s request) tellRetractRecorded \r ->
                (responseRetractedContract r, responseRetractedApportionment r)
    where
        state = openedState book
        scheduleFileText language = \case
            StatedScheduleUnreadable -> scheduleUnreadableText language
            StatedScheduleHeader -> scheduleHeaderText language
            StatedScheduleRow n -> scheduleRowText language n
            StatedScheduleEmpty -> scheduleEmptyText language
        success shown = Outcome (Notice Succeeded shown) 0
        write
            :: forall r
             . (CommandEnv -> BookState -> Either AppError (Committed r))
            -> (r -> [Text])
            -> IO Outcome
        write useCase shown =
            runUseCase book useCase >>= \case
                Left failure -> pure (Outcome (presentFailure lang (labelsFor state) failure) 1)
                Right (_, response) -> pure (success (shown response))
        onApportionment
            :: forall r
             . Attempt
            -> (CommandEnv -> BookState -> Either AppError (Committed r))
            -> (Language -> Text -> Text -> Text)
            -> (r -> (Text, Int))
            -> IO Outcome
        onApportionment attempt useCase done about = case attempt of
            Record -> write useCase \response ->
                let (shown, n) = about response in [done lang shown (T.show n)]
            DryRun -> do
                today <- localDay . zonedTimeToLocalTime <$> getZonedTime
                planned <- planUseCase book useCase
                pure case planned of
                    Left failure -> Outcome (presentFailure lang (labelsFor state) failure) 1
                    Right plan ->
                        let
                            after = committedState plan
                            (shown, n) = about (committedResponse plan)
                        in
                            success
                                ( sayTriedOnly lang
                                    : foldMap
                                        (presentApportionment lang after [])
                                        [ view
                                        | Right i <- [resolveContract (bookContracts after) shown]
                                        , view <- apportionmentViews today Nothing (openedTxHistory book) after
                                        , contractId (apportionedContract view) == i
                                        , apportionmentNumber (apportionmentAsOf view) == n
                                        ]
                                )
        -- 記録しても、試すだけでも、その結果の予定の注意を必ず見せる
        onLoan
            :: forall r
             . Attempt
            -> (CommandEnv -> BookState -> Either AppError (Committed r))
            -> (Text -> Text)
            -> (r -> Text)
            -> IO Outcome
        onLoan attempt useCase done = onLoanWith attempt useCase (const done)
        onLoanWith
            :: forall r
             . Attempt
            -> (CommandEnv -> BookState -> Either AppError (Committed r))
            -> (r -> Text -> Text)
            -> (r -> Text)
            -> IO Outcome
        onLoanWith attempt useCase done contractOf = do
            today <- localDay . zonedTimeToLocalTime <$> getZonedTime
            let
                viewIn history after shown =
                    [ view
                    | Right i <- [resolveContract (bookContracts after) shown]
                    , view <- scheduleViews today Nothing history after
                    , contractId (viewContract view) == i
                    ]
                refused failure = Outcome (presentFailure lang (labelsFor state) failure) 1
            case attempt of
                Record ->
                    runUseCase book useCase >>= \case
                        Left failure -> pure (refused failure)
                        Right (saved, response) ->
                            let
                                views = viewIn (openedTxHistory saved) (openedState saved) (contractOf response)
                            in
                                pure (success (done response (contractOf response) : foldMap (warningTexts lang) views))
                DryRun ->
                    either
                        refused
                        (\planned -> success (tried (committedState planned) (contractOf (committedResponse planned))))
                        <$> planUseCase book useCase
                    where
                        tried after shown =
                            sayTriedOnly lang
                                : foldMap (presentComingPayments lang after []) (viewIn (openedTxHistory book) after shown)
