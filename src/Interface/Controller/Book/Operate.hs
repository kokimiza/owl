{- | 記録の操作のコマンド（設計書 11.2）の入口：帳簿を開き、ユースケースを一度だけ実行して確定した Tx を保存する。

締め・期間・固定資産・報告・消込・照合・マスタなど。業務規則は持たず、結果は応答の識別子（短縮 ID）で示す。
拒否は終了コード 1、帳簿を開けない・保存できないときは 4（設計書 11.6）。
-}
module Interface.Controller.Book.Operate
    ( runOperation
    )
where

import Data.Maybe (isNothing)
import Data.Time.LocalTime (getZonedTime, localDay, zonedTimeToLocalTime)
import Data.UUID.Types (UUID)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Application.Command.Env (CommandEnv, Committed)
import Application.Command.Error (AppError)
import Application.Port.Ingestion.ImportStatement (ImportStatementResponse (..))
import Domain.Book (BookState)
import Domain.Ingestion (ImportResult (..))
import Infrastructure.OpenBook
import Interface.Catalog.Cli.Operation
    ( Done (..)
    , doneText
    , importCountsText
    , noBookText
    , statementUnreadableText
    )
import Interface.Catalog.Language (Language)
import Interface.Cli (Subject)
import Interface.Cli.Operation
    ( Operation (..)
    , transactionOption
    )
import Interface.Controller.Book.Operate.Asset
import Interface.Controller.Book.Operate.Chart
import Interface.Controller.Book.Operate.Classification
import Interface.Controller.Book.Operate.Compliance
import Interface.Controller.Book.Operate.Decision
import Interface.Controller.Book.Operate.Evidence
import Interface.Controller.Book.Operate.Fact
import Interface.Controller.Book.Operate.Ingestion
import Interface.Controller.Book.Operate.Journal
import Interface.Controller.Book.Operate.Master
import Interface.Controller.Book.Operate.Period
import Interface.Controller.Book.Operate.Recurring
import Interface.Controller.Book.Operate.Report
import Interface.Controller.Book.Operate.Settlement
import Interface.Controller.Book.Operate.Tax
import Interface.Controller.Book.Operate.Write
import Interface.Controller.Sandbox.Working (framed)
import Interface.Controller.Subject (openAs)
import Interface.Controller.Transaction.RecordTransaction (transactionFields, transactionUseCase)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Failure (labelsFor, presentFailure, presentFieldErrors)
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Interface.Presenter.Transaction.RecordTransaction (presentRecorded)


runOperation :: Language -> Subject -> KeyStore -> UUID -> FilePath -> Operation -> IO Outcome
runOperation lang subject keys peer root operation =
    openAs lang subject keys peer root >>= \case
        Left outcome -> pure outcome
        Right book
            | isNothing (openedRepository book) -> pure (Outcome (Notice Failed [noBookText lang]) 4)
            | otherwise -> framed lang book case operation of
                -- 画面の入力欄と同じ読み方をするので、欄の値のまま受け取る
                RecordTransactionOp given -> do
                    today <- localDay . zonedTimeToLocalTime <$> getZonedTime
                    case transactionUseCase (Map.fromList given <> Map.fromList (transactionFields today)) of
                        Left problems -> pure (Outcome (presentFieldErrors lang (T.pack . transactionOption) problems) 2)
                        Right useCase -> commit book useCase (\_ response -> presentRecorded lang response)
                ImportStatementOp file profile account coverage ->
                    importStatementFile book file profile account coverage >>= \case
                        Left (StatementUnreadable path) ->
                            pure (Outcome (Notice Failed [statementUnreadableText lang (T.pack path)]) 4)
                        Left (StatementRefused failure) -> pure (refusedOutcome book failure)
                        Right (_, response) ->
                            pure (Outcome (Notice Succeeded (importedLines response)) 0)
                OnPeriod chosen -> write book (periodWrite chosen)
                OnAsset chosen -> write book (assetWrite chosen)
                OnReport chosen -> write book (reportWrite chosen)
                OnSettlement chosen -> write book (settlementWrite chosen)
                OnTax chosen -> write book (taxWrite lang chosen)
                OnFact chosen -> write book (factWrite chosen)
                OnIngestion chosen -> write book (ingestionWrite chosen)
                OnEvidence chosen -> write book (evidenceWrite chosen)
                OnJournal chosen -> write book (journalWrite lang chosen)
                OnDecision chosen -> write book (decisionWrite chosen)
                OnChart chosen -> write book (chartWrite chosen)
                OnMaster chosen -> write book (masterWrite chosen)
                OnClassification chosen -> write book (classificationWrite chosen)
                OnRecurring chosen -> write book (recurringWrite lang chosen)
                OnCompliance chosen -> write book (complianceWrite lang chosen)
    where
        write book (Write useCase done shown more) =
            commit book useCase $ \saved response ->
                Notice Succeeded (doneText lang done (shown response) : more saved response)
        commit
            :: forall r
             . OpenBook
            -> (CommandEnv -> BookState -> Either AppError (Committed r))
            -> (BookState -> r -> Notice)
            -> IO Outcome
        commit book useCase present =
            runUseCase book useCase >>= \case
                Left failure -> pure (refusedOutcome book failure)
                Right (saved, response) -> pure (Outcome (present (openedState saved) response) 0)
        refusedOutcome book failure =
            Outcome (presentFailure lang (labelsFor (openedState book)) failure) $ case failure of
                NotSaved _ -> 4
                _ -> 1
        importedLines response =
            let
                ImportResult rows new duplicates review failed _ = responseImportResult response
            in
                [ doneText lang StatementImported [responseImport response, responseImportEvidence response]
                , importCountsText lang rows new duplicates review failed
                ]
