{- | 仕訳辞書（Master、設計書 6.23.4、FR-MST-005）。

よく使う仕訳の型。入力補助に限る：展開（'expandTemplate'）は編集可能な下書きの入力を
作るだけで、仕訳を確定しない（MS8）。展開後の仕訳は辞書 ID に依存せず、辞書の変更・
使用停止で過去の仕訳や作成済み下書きは変わらない。

'JournalTemplate' と 'JournalTemplateState' の構成子は公開しない。状態を変えられるのは
'decide' が検証して返した 'JournalTemplateEvent' を 'applyEvent' することだけである。
使用停止は削除ではなく、過去の記録からの参照は解決できる（MS4）。

明細の参照（科目・補助科目・取引先）は、登録・変更・再開・展開の時点で
'JournalTemplateContext' に対して検証する。使えなくなった参照を持つ辞書は、
内容を直すまで再開も展開もできない。
-}
module Domain.Master.JournalTemplate
    ( JournalTemplateId
    , TemplateLine (..)
    , JournalTemplateInput (..)
    , JournalTemplateStatus (..)
    , JournalTemplate
    , journalTemplateId
    , journalTemplateContent
    , journalTemplateStatus
    , isActive
    , JournalTemplateState
    , emptyJournalTemplates
    , findJournalTemplate
    , findAllJournalTemplates
    , JournalTemplateProblem (..)
    , findJournalTemplateProblem
    , JournalTemplateContext (..)
    , JournalTemplateCommand (..)
    , JournalTemplateEvent (..)
    , JournalTemplateError (..)
    , decide
    , commandOf
    , applyEvent
    , expandTemplate
    )
where

import Data.Data (Data)
import GHC.Generics (Generic)

import Domain.Master.JournalTemplate.Error
import Domain.Master.JournalTemplate.ExpansionService
import Domain.Master.JournalTemplate.State
import Domain.Master.JournalTemplate.TemplateService
import Domain.Master.JournalTemplate.Validation
import Domain.Shared.Reason (Reason)
import Domain.Shared.Validation (failure, toEither)


data JournalTemplateCommand
    = RegisterJournalTemplate JournalTemplateId JournalTemplateInput
    | ChangeJournalTemplate JournalTemplateId JournalTemplateInput Reason
    | DeactivateJournalTemplate JournalTemplateId Reason
    | ReactivateJournalTemplate JournalTemplateId Reason
    deriving stock (Data, Eq, Generic, Show)


-- | コマンドを検証してイベントを返す。
decide
    :: JournalTemplateContext
    -> JournalTemplateCommand
    -> JournalTemplateState
    -> Either [JournalTemplateError] [JournalTemplateEvent]
decide context command state = case command of
    RegisterJournalTemplate i content -> toEither (registerTemplate context i content state)
    ChangeJournalTemplate i content r -> withTemplate i \template -> changeTemplate context template content r
    DeactivateJournalTemplate i r -> withTemplate i \template -> deactivateTemplate template r
    ReactivateJournalTemplate i r -> withTemplate i \template -> reactivateTemplate context template r
    where
        withTemplate i k =
            toEither (maybe (failure [JournalTemplateNotFound i]) k (findJournalTemplate i state))


-- | そのイベントを生じる操作。届いた記録を判断し直すために使う。
commandOf :: JournalTemplateEvent -> JournalTemplateCommand
commandOf = \case
    JournalTemplateRegistered i content -> RegisterJournalTemplate i content
    JournalTemplateChanged i content r -> ChangeJournalTemplate i content r
    JournalTemplateDeactivated i r -> DeactivateJournalTemplate i r
    JournalTemplateReactivated i r -> ReactivateJournalTemplate i r
