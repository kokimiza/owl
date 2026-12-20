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

import Application.Command.Contract.ChangeContract (changeContract)
import Application.Command.Contract.LinkContractEvidence (linkContractEvidence)
import Application.Command.Contract.RegisterContract (registerContract)
import Application.Command.Contract.TerminateContract (terminateContract)
import Application.Command.Contract.UnlinkContractEvidence (unlinkContractEvidence)
import Application.Command.Env (CommandEnv, Committed)
import Application.Command.Error (AppError)
import Application.Port.Contract.ChangeContract
    ( ChangeContractRequest (..)
    , responseChangedContract
    )
import Application.Port.Contract.LinkContractEvidence
    ( LinkContractEvidenceRequest (..)
    , responseLinkedContract
    )
import Application.Port.Contract.RegisterContract (RegisterContractRequest (..), responseContract)
import Application.Port.Contract.TerminateContract
    ( TerminateContractRequest (..)
    , responseTerminatedContract
    )
import Application.Port.Contract.UnlinkContractEvidence
    ( UnlinkContractEvidenceRequest (..)
    , responseUnlinkedContract
    )
import Application.Port.Resolve.Reference (resolveContract)
import Domain.Book
    ( BookState
    , bookContracts
    )
import Domain.Contract (contractId)
import Domain.Shared.Actor (declaredUser)
import Infrastructure.OpenBook
import Interface.Catalog.Cli.Contract
import Interface.Catalog.Language (Language)
import Interface.Catalog.Token (defaultActorName)
import Interface.Cli (ContractAction (..))
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Contract.List (presentContractRow, presentContracts)
import Interface.Presenter.Failure (labelsFor, plainLabels, presentFailure)
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Query.ContractView (contractView, rowContract)


runContracts :: Language -> KeyStore -> UUID -> FilePath -> ContractAction -> IO Outcome
runContracts lang keys peer root action =
    openBook keys peer (declaredUser defaultActorName) root >>= \case
        Left err -> pure (Outcome (presentFailure lang plainLabels (NotSaved err)) 4)
        Right book
            | isNothing (openedRepository book) ->
                pure (Outcome (Notice Failed [noBookText lang]) 4)
            | otherwise -> run lang book action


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
    where
        state = openedState book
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
