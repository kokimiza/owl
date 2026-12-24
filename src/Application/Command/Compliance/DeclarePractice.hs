-- | 課税期間の保存の運用の申告（@owl compliance practice@、設計書 6.20.3、FR-ETX-004）。検索要件の扱いと、規則の前提への回答。
module Application.Command.Compliance.DeclarePractice
    ( declarePractice
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Data.Map.Strict qualified as Map

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Compliance.DeclarePractice
import Application.Port.Resolve.Error (RequestError (..), resolved)
import Domain.Book (BookCommand (..), BookState)
import Domain.LegalRule (Condition (..))
import Domain.Taxpayer (mkTaxPeriodId, taxPeriodText)

import Domain.Preservation qualified as P


declarePractice
    :: CommandEnv
    -> BookState
    -> DeclarePracticeRequest
    -> Either AppError (Committed DeclarePracticeResponse)
declarePractice env state request = do
    period <-
        requested
            ( resolved
                (maybe (Left [MalformedReference (dpPeriod request)]) Right (mkTaxPeriodId (dpPeriod request)))
            )
    committed <-
        commitCommands
            env
            state
            ( WritePreservation
                ( P.DeclarePractice
                    period
                    ( P.PracticeDeclaration
                        (dpArrangement request)
                        (Map.fromList [(Condition name, satisfied) | (name, satisfied) <- dpAnswers request])
                    )
                )
                :| []
            )
    pure $ respond committed \_ -> DeclarePracticeResponse (taxPeriodText period)
