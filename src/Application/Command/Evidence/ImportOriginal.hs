{- | 電子取引データの取得（FR-EVD-001・FR-STG-003・FR-MST-004）。原本・確認した記載事項・保存先・検証を一つの Tx に記録する。

記載の取引先が取引先マスタにあれば、同じ記録で証憑と結ぶ。なければ、書類に書かれた名称だけを残す。
-}
module Application.Command.Evidence.ImportOriginal (acquireOriginal) where

import Control.Applicative ((<|>))
import Control.Monad (join)
import Data.Foldable (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isNothing)

import Application.Command.Env
import Application.Command.Error (AppError, requested)
import Application.Command.Run (commitCommands)
import Application.Port.Evidence.ImportOriginal
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (findCounterpartyByIdOrName)
import Domain.Actor (subjectNameIn)
import Domain.Book (BookCommand (..), BookState, bookActors, bookCounterparties, bookStorage)
import Domain.Master.Counterparty (counterpartyContent, counterpartyName, findCounterparty)

import Domain.Evidence qualified as E
import Domain.Preservation qualified as P
import Domain.Storage qualified as S


acquireOriginal
    :: CommandEnv -> BookState -> ImportOriginalRequest -> Either AppError (Committed E.EvidenceId)
acquireOriginal env state (ImportOriginalRequest e input written disk locator) = do
    party <-
        requested
            ( traverse
                (resolved . findCounterpartyByIdOrName (bookCounterparties state))
                (E.dfCounterpartyName written)
            )
    let
        linked = join party
        -- ID で指定されたときも、書類の記載事項には ID ではなく名称を残す
        registeredName =
            counterpartyName . counterpartyContent
                <$> (linked >>= (`findCounterparty` bookCounterparties state))
        fields = written {E.dfCounterpartyName = registeredName <|> E.dfCounterpartyName written}
    fmap (e <$) $
        commitCommands
            env
            state
            ( WriteEvidence (E.AcquireEvidence e input {E.eiCounterparty = linked})
                :| ( [WriteEvidence (E.ConfirmDocumentFields e fields) | fields /= E.noDocumentFields]
                        <> [WritePreservation (P.ClassifyEvidence e Nothing)]
                        <> [WriteStorage (S.RegisterStorage storage disk) | isNothing existing]
                        <> [ WriteStorage (S.RegisterLocation location details now)
                           , WriteStorage (S.RecordVerification verification)
                           ]
                   )
            )
    where
        existing = find ((== S.identity disk) . S.identity . S.storageInput) (S.findAllStorage (bookStorage state))
        storage = maybe (freshId 1 env) S.storageId existing
        location = freshId 2 env
        now = envRecordedAt env
        custodian = subjectNameIn (bookActors state) (recordedBy env)
        details = S.LocationInput e (E.eiArtifact input) storage locator custodian 0
        hash = Just (E.eiHash input)
        verification =
            S.Verification
                (freshId 3 env)
                location
                S.ContentHashVerified
                now
                (recordedBy env)
                "sha256/evidence/1"
                hash
                hash
                S.Passed
