-- | 証憑の原本の例外的な削除の宣言（@owl redact --original@、設計書 9.15、DEC-022）。保存義務が残れば拒否する。実体の削除は、宣言を保存した後に外殻が行う。
module Application.Command.Evidence.RedactOriginal
    ( redactOriginal
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Evidence.RedactOriginal
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayEvidenceIn, resolveEvidence)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookEvidence)
import Domain.Redaction (RedactionCommand (..))


redactOriginal
    :: CommandEnv
    -> BookState
    -> RedactOriginalRequest
    -> Either AppError (Committed RedactOriginalResponse)
redactOriginal env state request = do
    (evidence, reason) <-
        requested
            ( (,)
                <$> resolved (resolveEvidence (bookEvidence state) (roEvidence request))
                <*> resolved (resolveReason "理由" (roReason request))
            )
    committed <- commitCommands env state (Redact (RedactOriginal evidence reason (envToday env)) :| [])
    pure $ respond committed \after -> RedactOriginalResponse (displayEvidenceIn (bookEvidence after) evidence)
