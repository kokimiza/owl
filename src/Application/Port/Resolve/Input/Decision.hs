-- | 会計判断の入力（Port）。
module Application.Port.Resolve.Input.Decision
    ( OutcomeRequest (..)
    , AmendsRequest (..)
    , ChangeRequest (..)
    , DecisionRequest (..)
    , PeriodEffectRequest (..)
    , resolveDecisionInput
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Application.Port.Resolve.Error
import Application.Port.Resolve.Input.Journal
import Application.Port.Resolve.Reference (resolveAssessment, resolveEntry, resolveSubject)
import Application.Port.Resolve.Value (resolveAccount, resolveReason)
import Domain.Book (BookState, bookAssessments, bookChart, bookLedger)
import Domain.Decision
    ( Amends (..)
    , DecisionInput (..)
    , DecisionKind
    , Outcome (..)
    , PeriodEffect (..)
    )
import Domain.Period.FiscalYear (FiscalYearId (..))
import Domain.Policy (Treatment)
import Domain.Shared.Actor (Actor)
import Domain.Shared.Change (ChangeCategory (..))
import Domain.Shared.Id (PolicyRef (..), mkPolicyId)
import Domain.Shared.Money (functionalMoney)


data OutcomeRequest
    = PostLines (NonEmpty LineRequest)
    | -- | 確定仕訳を訂正・差額修正する明細（6.17.6）
      AmendLines AmendsRequest (NonEmpty LineRequest)
    | NoPostingBecause (Maybe Text)
    deriving stock (Eq, Show)


-- | 訂正の方式と、対象の仕訳（@JE-@）。
data AmendsRequest = CorrectEntry Text | AdjustEntry Text
    deriving stock (Eq, Show)


-- | 会計上の変更区分。方針は識別子と版、誤謬の評価は短縮 ID（@ASM-@）で指定する。
data ChangeRequest
    = ChangePolicy Text Integer
    | ChangeEstimate
    | ChangePresentation
    | ChangeErrorCorrection (NonEmpty Text)
    | ChangeNone
    deriving stock (Eq, Show)


{- | 会計判断の内容。対象は短縮 ID（@EVT-@・@DEC-@・@JE-@）で指定する。
理由を省略したときに既定の理由を使えるかは、ドメインが方針から判断する。
-}
data DecisionRequest = DecisionRequest {
    drSubjects :: NonEmpty Text
    , drKind :: DecisionKind
    , drTreatment :: Treatment
    , drOutcome :: OutcomeRequest
    , drReason :: Maybe Text
    , drBasisFacts :: [(Text, Text)]
    , drEffectiveOn :: Day
    , drManual :: Bool
    , drChange :: Maybe ChangeRequest
    , drPeriodEffects :: [PeriodEffectRequest]
    -- ^ 遡及処理の期間別影響額（6.17.8）。誤謬の訂正か方針の変更にだけ付ける。
    , drImpracticable :: Maybe (Text, Text)
    -- ^ これより前は実務上算定できない年度と、その理由。
    }
    deriving stock (Eq, Show)


-- | 期間別影響額：年度の ID・科目コード・その年度内の増減（借方を正、円）。
data PeriodEffectRequest = PeriodEffectRequest {
    perYear :: Text
    , perAccount :: Text
    , perAmount :: Integer
    }
    deriving stock (Eq, Show)


-- | 判断者と判断日は、リクエストではなく実行の文脈から与える。
resolveDecisionInput :: BookState -> Actor -> Day -> DecisionRequest -> Resolving DecisionInput
resolveDecisionInput state actor decidedOn request =
    ( \subjects outcome reason change effects impracticable ->
        DecisionInput {
            inputSubjects = subjects
            , inputKind = drKind request
            , inputTreatment = drTreatment request
            , inputOutcome = outcome
            , inputReason = reason
            , inputBasisFacts = drBasisFacts request
            , inputEstimates = []
            , inputCalculation = Nothing
            , inputActor = actor
            , inputDecidedOn = decidedOn
            , inputEffectiveOn = drEffectiveOn request
            , inputManual = drManual request
            , inputChange = change
            , inputPeriodEffects = effects
            , inputImpracticable = impracticable
            }
    )
        <$> traverse (resolved . resolveSubject state) (drSubjects request)
        <*> outcomeOf (drOutcome request)
        <*> traverse (resolved . resolveReason "reason") (drReason request)
        <*> traverse changeOf (drChange request)
        <*> traverse effectOf (drPeriodEffects request)
        <*> traverse
            (\(year, why) -> (FiscalYearId year,) <$> resolved (resolveReason "impracticable" why))
            (drImpracticable request)
    where
        effectOf e =
            (\account -> PeriodEffect (FiscalYearId (perYear e)) account (functionalMoney (perAmount e)) Nothing)
                <$> resolved (resolveAccount (bookChart state) (perAccount e))
        outcomeOf = \case
            PostLines ls -> (`Postings` Nothing) <$> traverse (resolveLineInput state) ls
            AmendLines how ls -> flip Postings . Just <$> amendsOf how <*> traverse (resolveLineInput state) ls
            NoPostingBecause note -> pure (NoPosting note)
        amendsOf = \case
            CorrectEntry ref -> AmendsByCorrection <$> resolved (resolveEntry (bookLedger state) ref)
            AdjustEntry ref -> AmendsByAdjustment <$> resolved (resolveEntry (bookLedger state) ref)
        changeOf = \case
            ChangePolicy slug version ->
                resolved
                    ( maybe
                        (Left [MalformedReference slug])
                        (Right . PolicyChange . (`PolicyRef` version))
                        (mkPolicyId slug)
                    )
            ChangeEstimate -> pure EstimateChange
            ChangePresentation -> pure PresentationChange
            ChangeErrorCorrection refs ->
                ErrorCorrection <$> traverse (resolved . resolveAssessment (bookAssessments state)) refs
            ChangeNone -> pure NotAnAccountingChange
