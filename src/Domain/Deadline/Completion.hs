-- | 期限を済ませた記録（集約）。
module Domain.Deadline.Completion
    ( DeadlineCompletion (..)
    , DeadlineCompletionState (..)
    , emptyDeadlineCompletions
    , findCompletion
    , DeadlineCommand (..)
    , DeadlineEvent (..)
    , DeadlineError (..)
    , DeadlineContext (..)
    , commandOf
    , decide
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Map.Strict (Map)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Deadline.Derivation
import Domain.Shared.Reason (Reason)
import Domain.Shared.Text (isBlank)
import Domain.Shared.Validation (check, toEither)


-- | 期限の完了記録（申告・納付・支払いを済ませたこと）。
data DeadlineCompletion = DeadlineCompletion {
    completionKey :: DeadlineKey
    , completionOn :: Day
    , completionNote :: Maybe Text
    }
    deriving stock (Data, Eq, Generic, Show)


newtype DeadlineCompletionState = DeadlineCompletionState (Map DeadlineKey DeadlineCompletion)
    deriving stock (Data, Eq, Generic, Show)


emptyDeadlineCompletions :: DeadlineCompletionState
emptyDeadlineCompletions = DeadlineCompletionState Map.empty


findCompletion :: DeadlineKey -> DeadlineCompletionState -> Maybe DeadlineCompletion
findCompletion key (DeadlineCompletionState m) = Map.lookup key m


data DeadlineCommand
    = CompleteDeadline DeadlineKey Day (Maybe Text)
    | ReopenDeadline DeadlineKey Reason
    deriving stock (Data, Eq, Generic, Show)


data DeadlineEvent
    = DeadlineCompleted {completedDeadline :: DeadlineKey, completedDay :: Day, completedNote :: Maybe Text}
    | DeadlineReopened DeadlineKey Reason
    deriving stock (Data, Eq, Generic, Show)


data DeadlineError
    = DeadlineAlreadyCompleted DeadlineKey
    | DeadlineNotCompleted DeadlineKey
    | BlankDeadlineNote
    | -- | 帳簿の属性・採用した規則・契約台帳から導出できない期限
      UnknownDeadline DeadlineKey
    deriving stock (Data, Eq, Generic, Show)


{- | 期限の判断に要る、帳簿のほかの集約からの事実：帳簿から導出できる期限か。
完了を記録できるのは導出できる期限だけ。
-}
newtype DeadlineContext = DeadlineContext {isDerivableDeadline :: DeadlineKey -> Bool}


-- | 記録されたイベントから、記録した操作を組み立て直す。
commandOf :: DeadlineEvent -> DeadlineCommand
commandOf = \case
    DeadlineCompleted key on note -> CompleteDeadline key on note
    DeadlineReopened key reason -> ReopenDeadline key reason


decide
    :: DeadlineContext
    -> DeadlineCommand
    -> DeadlineCompletionState
    -> Either [DeadlineError] [DeadlineEvent]
decide context command state = case command of
    CompleteDeadline key on note ->
        toEither $
            [DeadlineCompleted key on note]
                <$ ( check (isDerivableDeadline context key) (UnknownDeadline key)
                        *> check (isNothing (findCompletion key state)) (DeadlineAlreadyCompleted key)
                        *> check (maybe True (not . isBlank) note) BlankDeadlineNote
                   )
    ReopenDeadline key reason ->
        toEither $
            [DeadlineReopened key reason]
                <$ check (maybe False (const True) (findCompletion key state)) (DeadlineNotCompleted key)


-- | 検証済みのイベントを反映する。検証はしない（設計書 4.3 規則1）。
applyEvent :: DeadlineCompletionState -> DeadlineEvent -> DeadlineCompletionState
applyEvent (DeadlineCompletionState m) = \case
    DeadlineCompleted key on note ->
        DeadlineCompletionState (Map.insert key (DeadlineCompletion key on note) m)
    DeadlineReopened key _ -> DeadlineCompletionState (Map.delete key m)
