{- | 記録した自由記述の値の抹消の宣言（@owl redact --value@、設計書 9.15.3、DEC-031）。

帳簿の記載事項の保存期間を評価する日は、値を持つ記録に触れるすべての Tx（@history@）の日付のうち最も遅いものとする
（取引先の名前のように、後の期間の記録からも参照される値を、登録した期間だけを見て消さない）。
値の実体は、宣言を保存した後に外殻が消す。
-}
module Application.Command.Evidence.RedactValues
    ( redactValues
    )
where

import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Time.Calendar (Day)
import Data.Time.LocalTime (localDay, utcToLocalTime)
import Data.Typeable (Proxy (..), typeRep)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Evidence.RedactValues
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, TxHeader (..))
import Domain.Event (DomainEvent (..), latestDay, touchedRecordKinds, touchedRecords)
import Domain.Redaction (RedactableValue (..), RedactionCommand (..))
import Domain.Shared.Id (Id (..), Kind (KEvidence, KTx))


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
                (selectedField v)
                (lastDayOf (selectedTx v) (selectedEvent v))
                (evidenceOf (selectedEvent v))
        lastDayOf :: Id 'KTx -> DomainEvent -> Day
        lastDayOf tx event =
            -- 履歴に見つからなければ、今日まで使われているものとして評価する
            maybe (envToday env) maximum . nonEmpty $
                [ day
                | (h, es) <- history
                , e <- es
                , (txId h == tx && e == event) || not (Set.disjoint (touchedRecords event) (touchedRecords e))
                , day <- localDay (utcToLocalTime (envBookZone env) (txRecordedAt h)) : foldMap pure (latestDay e)
                ]
        -- 証憑の記録なら、その証憑の保存義務も評価する
        evidenceOf event = case event of
            EvidenceEvent _ ->
                [ Id u
                | (u, kind) <- Map.toList (touchedRecordKinds event)
                , kind == typeRep (Proxy :: Proxy (Id 'KEvidence))
                ]
            _ -> []
