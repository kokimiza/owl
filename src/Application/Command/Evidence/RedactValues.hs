{- | 記録した自由記述の値の抹消の宣言（@owl redact --value@、設計書 9.15.3、DEC-031）。

帳簿の記載事項の保存期間を評価する日は、値を持つ記録に触れるすべての Tx（@history@）の日付のうち最も遅いものとする
（取引先の名前のように、後の期間の記録からも参照される値を、登録した期間だけを見て消さない）。
値の実体は、宣言を保存した後に外殻が消す。
-}
module Application.Command.Evidence.RedactValues
    ( redactValues
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Evidence.RedactValues
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, TxHeader (..))
import Domain.Book.RedactionScope (describedEvidence, lastUsedOn)
import Domain.Event (DomainEvent (..))
import Domain.Redaction (RedactableValue (..), RedactionCommand (..))


redactValues
    :: [(TxHeader, [DomainEvent])]
    -> CommandEnv
    -> BookState
    -> RedactValuesRequest
    -> Either AppError (Committed RedactValuesResponse)
redactValues history env state request = do
    reason <- requested (resolved (resolveReason "理由" (rvReason request)))
    committed <-
        commitCommands
            env
            state
            (Redact (RedactValues (redactable <$> rvValues request) reason (envToday env)) :| [])
    pure $ respond committed \_ -> RedactValuesResponse (length (rvValues request))
    where
        redactable v =
            RedactableValue
                (selectedTx v)
                (selectedSlot v)
                (selectedEventNumber v)
                (selectedField v)
                (lastUsedOn (envBookZone env) (envToday env) history (selectedTx v) (selectedEvent v))
                (describedEvidence (selectedEvent v))
