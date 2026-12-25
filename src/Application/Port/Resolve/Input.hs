{- | 複数のユースケースが共有する入力の詰め替え：経済的事実の内容・仕訳明細・会計判断・消込の内容・証憑のファイル・耐用年数の見積り・締めの承認・拠点の内容（Port）。

利用者が入力する形（科目コード・短縮 ID・整数の金額）を、ドメインの入力に詰め替える。
問題は集めて返し、ドメインの検証（判断の可否・仕訳の貸借など）は行わない。
-}
module Application.Port.Resolve.Input
    ( FactContentRequest (..)
    , resolveFactContent
    , LineRequest (..)
    , resolveLineInput
    , OutcomeRequest (..)
    , AmendsRequest (..)
    , ChangeRequest (..)
    , DecisionRequest (..)
    , PeriodEffectRequest (..)
    , resolveDecisionInput
    , AnswerRequest (..)
    , MeasureRequest (..)
    , AssessmentContentRequest (..)
    , AssessmentRequest (..)
    , resolveAssessmentInput
    , JournalRequest (..)
    , resolveJournalTarget
    , ReverseOnRequest (..)
    , resolveReversalPlan
    , AxisRequest (..)
    , TagRequest (..)
    , resolveAxis
    , resolveAxisValues
    , resolveLineTags
    , AllocationRequest (..)
    , ClearingRequest (..)
    , resolveClearingInput
    , EvidenceFileRequest (..)
    , resolveEvidenceInput
    , EstimateRequest (..)
    , toEstimateInput
    , AckRequest (..)
    , resolveAck
    , OfficeRequest (..)
    , toOfficeInput
    , CounterpartyRequest (..)
    , resolveCounterpartyInput
    , TemplateLineRequest (..)
    , JournalTemplateRequest (..)
    , resolveJournalTemplateInput
    , resolveTemplateLine
    , ProfileRequest (..)
    , PeriodProfileResponse (..)
    , resolveProfile
    )
where

import Application.Port.Resolve.Input.Assessment
import Application.Port.Resolve.Input.Classification
import Application.Port.Resolve.Input.Decision
import Application.Port.Resolve.Input.Fact
import Application.Port.Resolve.Input.Journal
import Application.Port.Resolve.Input.Master
import Application.Port.Resolve.Input.Period

