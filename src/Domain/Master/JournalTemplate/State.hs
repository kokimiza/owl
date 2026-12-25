-- | 仕訳辞書の内容・状態・イベントと、その反映（設計書 6.23.4）。
module Domain.Master.JournalTemplate.State
    ( JournalTemplateId
    , TemplateLine (..)
    , JournalTemplateInput (..)
    , JournalTemplateStatus (..)
    , JournalTemplate (..)
    , JournalTemplateState (..)
    , JournalTemplateProblem (..)
    , JournalTemplateEvent (..)
    , isActive
    , emptyJournalTemplates
    , findJournalTemplate
    , findAllJournalTemplates
    , findJournalTemplateProblem
    , applyEvent
    )
where

import Data.Data (Data)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Text (Text)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Book.Account (AccountId, Side (..), SubaccountId)
import Domain.Master.Counterparty (CounterpartyId)
import Domain.Shared.Id
import Domain.Shared.Money (Positive)
import Domain.Shared.Reason (Reason)


type JournalTemplateId = Id 'KJournalTemplate


-- | 辞書の明細の型。金額は空欄にでき、記帳のときに入力する（FR-MST-005）。
data TemplateLine = TemplateLine {
    tlAccount :: AccountId
    , tlSubaccount :: Maybe SubaccountId
    , tlCounterparty :: Maybe CounterpartyId
    , tlSide :: Side
    , tlAmount :: Maybe Positive
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 利用者が入力する仕訳辞書の内容。
data JournalTemplateInput = JournalTemplateInput {
    jtName :: Text
    , jtSearchTerms :: [Text]
    , jtDescription :: Text
    , jtLines :: NonEmpty TemplateLine
    }
    deriving stock (Data, Eq, Generic, Show)


data JournalTemplateStatus = Active | Inactive Reason
    deriving stock (Data, Eq, Generic, Show)


data JournalTemplate = JournalTemplate {
    journalTemplateId :: JournalTemplateId
    , journalTemplateContent :: JournalTemplateInput
    , journalTemplateStatus :: JournalTemplateStatus
    }
    deriving stock (Data, Eq, Generic, Show)


newtype JournalTemplateState = JournalTemplateState (Map JournalTemplateId JournalTemplate)
    deriving stock (Data, Eq, Generic, Show)


-- | 展開に使えない理由（MS4）。
data JournalTemplateProblem = UnknownJournalTemplate | InactiveJournalTemplate
    deriving stock (Data, Eq, Generic, Show)


data JournalTemplateEvent
    = JournalTemplateRegistered JournalTemplateId JournalTemplateInput
    | JournalTemplateChanged JournalTemplateId JournalTemplateInput Reason
    | JournalTemplateDeactivated JournalTemplateId Reason
    | JournalTemplateReactivated JournalTemplateId Reason
    deriving stock (Data, Eq, Generic, Show)


isActive :: JournalTemplate -> Bool
isActive = (== Active) . journalTemplateStatus


emptyJournalTemplates :: JournalTemplateState
emptyJournalTemplates = JournalTemplateState Map.empty


findJournalTemplate :: JournalTemplateId -> JournalTemplateState -> Maybe JournalTemplate
findJournalTemplate i (JournalTemplateState m) = Map.lookup i m


findAllJournalTemplates :: JournalTemplateState -> [JournalTemplate]
findAllJournalTemplates (JournalTemplateState m) = Map.elems m


-- | 展開に使えるか（MS4）。使用停止した辞書自体は引ける。
findJournalTemplateProblem
    :: JournalTemplateState -> JournalTemplateId -> Maybe JournalTemplateProblem
findJournalTemplateProblem state i = case findJournalTemplate i state of
    Nothing -> Just UnknownJournalTemplate
    Just template
        | isActive template -> Nothing
        | otherwise -> Just InactiveJournalTemplate


-- | 検証済みのイベントを反映する。検証はしない（設計書 4.3 規則1）。
applyEvent :: JournalTemplateState -> JournalTemplateEvent -> JournalTemplateState
applyEvent (JournalTemplateState m) = \case
    JournalTemplateRegistered i content ->
        JournalTemplateState (Map.insert i (JournalTemplate i content Active) m)
    JournalTemplateChanged i content _ -> on i \template -> template {journalTemplateContent = content}
    JournalTemplateDeactivated i r -> on i \template -> template {journalTemplateStatus = Inactive r}
    JournalTemplateReactivated i _ -> on i \template -> template {journalTemplateStatus = Active}
    where
        on i f = JournalTemplateState (Map.adjust f i m)
