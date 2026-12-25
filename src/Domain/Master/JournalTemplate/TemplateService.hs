-- | 仕訳辞書の登録・変更・使用停止の判断（設計書 6.23.4）。
module Domain.Master.JournalTemplate.TemplateService
    ( registerTemplate
    , changeTemplate
    , deactivateTemplate
    , reactivateTemplate
    )
where

import Data.Maybe (isNothing)

import Domain.Master.JournalTemplate.Error
import Domain.Master.JournalTemplate.State
import Domain.Master.JournalTemplate.Validation
import Domain.Shared.Reason (Reason)
import Domain.Shared.Validation (Validation, check, failure)


registerTemplate
    :: JournalTemplateContext
    -> JournalTemplateId
    -> JournalTemplateInput
    -> JournalTemplateState
    -> Validation [JournalTemplateError] [JournalTemplateEvent]
registerTemplate context i content state =
    [JournalTemplateRegistered i content]
        <$ ( check (isNothing (findJournalTemplate i state)) (DuplicateJournalTemplateId i)
                *> validateContent context content
           )


changeTemplate
    :: JournalTemplateContext
    -> JournalTemplate
    -> JournalTemplateInput
    -> Reason
    -> Validation [JournalTemplateError] [JournalTemplateEvent]
changeTemplate context template content r =
    [JournalTemplateChanged i content r]
        <$ ( validateContent context content
                *> check (journalTemplateContent template /= content) (JournalTemplateUnchanged i)
           )
    where
        i = journalTemplateId template


deactivateTemplate
    :: JournalTemplate -> Reason -> Validation [JournalTemplateError] [JournalTemplateEvent]
deactivateTemplate template r =
    [JournalTemplateDeactivated i r] <$ check (isActive template) (JournalTemplateAlreadyInactive i)
    where
        i = journalTemplateId template


-- | 使用を再開する。止めている間に使えなくなった科目や取引先を指していれば断る。
reactivateTemplate
    :: JournalTemplateContext
    -> JournalTemplate
    -> Reason
    -> Validation [JournalTemplateError] [JournalTemplateEvent]
reactivateTemplate context template r
    | isActive template = failure [JournalTemplateAlreadyActive i]
    | otherwise =
        [JournalTemplateReactivated i r] <$ validateReferences context (journalTemplateContent template)
    where
        i = journalTemplateId template
