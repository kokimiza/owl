-- | 会計判断と検討の構文。
module Interface.Cli.Operation.Decision
    ( decideOperation
    , assessOperation
    , decisionOperation
    , assessmentOperation
    )
where

import Control.Monad (guard)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Text.Read (readMaybe)

import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T

import Application.Port.Assessment.ConfirmAssessment (ConfirmAssessmentRequest (..))
import Application.Port.Assessment.ProposeAssessment (ProposeAssessmentRequest (..))
import Application.Port.Assessment.SupersedeAssessment (SupersedeAssessmentRequest (..))
import Application.Port.Assessment.WithdrawAssessment (WithdrawAssessmentRequest (..))
import Application.Port.Decision.ConfirmDecision (ConfirmDecisionRequest (..))
import Application.Port.Decision.ProposeDecision (ProposeDecisionRequest (..))
import Application.Port.Decision.RecordDecision (RecordDecisionRequest (..))
import Application.Port.Decision.SupersedeDecision (SupersedeDecisionRequest (..))
import Application.Port.Decision.WithdrawProposal (WithdrawProposalRequest (..))
import Application.Port.Resolve.Input
    ( AmendsRequest (..)
    , AnswerRequest (..)
    , AssessmentContentRequest (..)
    , AssessmentRequest (..)
    , ChangeRequest (..)
    , DecisionRequest (..)
    , JournalRequest (..)
    , MeasureRequest (..)
    , OutcomeRequest (..)
    , PeriodEffectRequest (..)
    )
import Domain.Assessment
    ( ErrorConclusion (..)
    , FactorKind (..)
    , Materiality (..)
    , QualitativeFactor (..)
    )
import Domain.Decision (DecisionKind (..))
import Domain.Policy (StandardRef (..), Treatment (..))
import Domain.Shared.Text (isBlank)
import Interface.Catalog.Token (treatmentTokens)
import Interface.Cli.Args
import Interface.Cli.Operation.Type
import Interface.Cli.Operation.Word


-- | @owl decide confirm <DEC> [--desc 摘要 [--post]] | withdraw <DEC> --reason@（FR-DEC-007）
decideOperation :: [String] -> Maybe (FilePath, Operation)
decideOperation args = do
    (book, a) <- parsed ["--post"] [] ["--desc", "--reason", "--reverse-on"] args
    reverseOn <- traverse reverseOnOf (text "--reverse-on" a)
    guard (isNothing reverseOn || isJust (text "--desc" a))
    fmap (book,) $ case positional a of
        ["confirm", decision] ->
            Just
                ( OnDecision
                    ( ConfirmDecisionOp
                        ( ConfirmDecisionRequest
                            (T.pack decision)
                            ((\desc -> JournalRequest desc (flag "--post" a) reverseOn) <$> text "--desc" a)
                        )
                    )
                )
        ["withdraw", decision] -> reasoned a (\i r -> OnDecision (WithdrawProposalOp (WithdrawProposalRequest i r))) decision
        _ -> Nothing


-- | @owl assess confirm <ASM> | withdraw <ASM> --reason@（FR-CHG-002〜004）
assessOperation :: [String] -> Maybe (FilePath, Operation)
assessOperation args = do
    (book, a) <- parsed [] [] ["--reason"] args
    fmap (book,) $ case positional a of
        ["confirm", assessment] -> Just (OnDecision (ConfirmAssessmentOp (ConfirmAssessmentRequest (T.pack assessment))))
        ["withdraw", assessment] ->
            reasoned a (\i r -> OnDecision (WithdrawAssessmentOp (WithdrawAssessmentRequest i r))) assessment
        _ -> Nothing


{- | @owl decide new <対象>… <判断>@ と @owl decide supersede <DEC> <対象>… <判断> --because R@（FR-DEC-*）。
判断：@--kind recognition|non-recognition|measurement|classification|estimate|settlement --treatment T
--date D (--line L… --desc 摘要 [--post] [--correct JE | --adjust JE] | --no-posting [--why T]) [--reason R]
[--change estimate|presentation|policy:NAME\@V|error:ASM,ASM] [--manual] [--propose]
[--basis 項目=値]… [--effect 年度:科目:増減]… [--impracticable 年度=理由]@。
@--desc@ と @--post@ は作る仕訳の摘要と、下書きにとどめず確定するか。@--propose@ は確定せず提案として記録し、
仕訳は @owl decide confirm@ で作る。@--basis@ は判断の基礎とした事実、@--effect@ は遡及処理の期間別影響額
（借方を正）、@--impracticable@ はこれより前は実務上算定できない年度とその理由（6.17.8）。
-}
decisionOperation :: [String] -> Maybe (FilePath, Operation)
decisionOperation args = do
    (book, a) <-
        parsed
            ["--no-posting", "--manual", "--propose", "--post"]
            ["--line", "--basis", "--effect"]
            [ "--kind"
            , "--treatment"
            , "--date"
            , "--correct"
            , "--adjust"
            , "--why"
            , "--reason"
            , "--change"
            , "--because"
            , "--impracticable"
            , "--desc"
            , "--reverse-on"
            ]
            args
    basis <- traverse assignment (many "--basis" a)
    effects <- traverse effectOf (many "--effect" a)
    impracticable <- traverse assignment (text "--impracticable" a)
    kind <-
        lookup "--kind" (valued a)
            >>= ( `lookup`
                    [ ("recognition", Recognition)
                    , ("non-recognition", NonRecognition)
                    , ("measurement", Measurement)
                    , ("classification", Classification)
                    , ("estimate", Estimate)
                    , ("settlement", Settlement)
                    ]
                )
    treatment <-
        (\t -> fromMaybe (OtherTreatment t) (lookup t treatmentTokens)) <$> required "--treatment" a
    effective <- day "--date" a
    lines' <- traverse lineOf (many "--line" a)
    outcome <- case (NE.nonEmpty lines', flag "--no-posting" a, text "--correct" a, text "--adjust" a) of
        (Just ls, False, Nothing, Nothing) -> Just (PostLines ls)
        (Just ls, False, Just entry, Nothing) -> Just (AmendLines (CorrectEntry entry) ls)
        (Just ls, False, Nothing, Just entry) -> Just (AmendLines (AdjustEntry entry) ls)
        (Nothing, True, Nothing, Nothing) -> Just (NoPostingBecause (text "--why" a))
        _ -> Nothing
    change <- traverse changeOf (text "--change" a)
    -- 明細と摘要がそろっているかはドメインが判断する（D3）。提案では仕訳を作らない（確定のときに指定する）
    reverseOn <- traverse reverseOnOf (text "--reverse-on" a)
    let
        journal = (\desc -> JournalRequest desc (flag "--post" a) reverseOn) <$> text "--desc" a
    guard (isNothing reverseOn || isJust journal)
    let
        decision subjects =
            DecisionRequest {
                drSubjects = subjects
                , drKind = kind
                , drTreatment = treatment
                , drOutcome = outcome
                , drReason = text "--reason" a
                , drBasisFacts = basis
                , drEffectiveOn = effective
                , drManual = flag "--manual" a
                , drChange = change
                , drPeriodEffects = effects
                , drImpracticable = impracticable
                }
    fmap (book,) $ case positional a of
        "new" : subjects
            | Just ss <- NE.nonEmpty (map T.pack subjects)
            , isNothing (text "--because" a) ->
                Just $
                    if flag "--propose" a
                        then OnDecision (ProposeDecisionOp (ProposeDecisionRequest (decision ss)))
                        else OnDecision (RecordDecisionOp (RecordDecisionRequest (decision ss) journal))
        "supersede" : old : subjects
            | Just ss <- NE.nonEmpty (map T.pack subjects)
            , not (flag "--propose" a) ->
                ( \because ->
                    OnDecision
                        (SupersedeDecisionOp (SupersedeDecisionRequest (T.pack old) (decision ss) because journal))
                )
                    <$> required "--because" a
        _ -> Nothing
    where
        effectOf t = case T.splitOn ":" t of
            [year, account, amount] -> PeriodEffectRequest year account <$> readMaybe (T.unpack amount)
            _ -> Nothing
        changeOf t = case T.breakOn ":" t of
            ("estimate", "") -> Just ChangeEstimate
            ("presentation", "") -> Just ChangePresentation
            ("none", "") -> Just ChangeNone
            ("policy", rest) -> uncurry ChangePolicy <$> policyVersionOf (T.drop 1 rest)
            ("error", rest) -> ChangeErrorCorrection <$> NE.nonEmpty (filter (not . T.null) (T.splitOn "," (T.drop 1 rest)))
            _ -> Nothing


{- | @owl assess error <対象>… --existed A --obtainable A --reasonable A --conclusion prior|current|not-error [--known-on D]@ と
@owl assess materiality <ASM>… [--other ASM]… [--measure 名前:誤謬:基準名:基準額]… [--factor 要素:yes|no:説明]…
--conclusion material|not-material@（FR-CHG-002〜004）。共通：@--reason R [--standard ias8]…@。
回答 A は @yes|no|undetermined:理由@。@owl assess supersede <ASM> error|materiality …  --because R@ は改める。
-}
assessmentOperation :: [String] -> Maybe (FilePath, Operation)
assessmentOperation args = do
    (book, a) <-
        parsed
            []
            ["--other", "--measure", "--factor", "--standard"]
            ["--existed", "--obtainable", "--reasonable", "--conclusion", "--known-on", "--reason", "--because"]
            args
    standards <- traverse standardOf (many "--standard" a)
    reason <- required "--reason" a
    let
        assessment content = AssessmentRequest content reason standards
        answer name = do
            (word, rest) <- T.breakOn ":" <$> text name a
            because <- T.stripPrefix ":" rest
            make <- lookup word [("yes", YesBecause), ("no", NoBecause), ("undetermined", UndeterminedBecause)]
            make because <$ guard (not (isBlank because))
        contentOf = \case
            "error" : subjects -> do
                ss <- NE.nonEmpty (map T.pack subjects)
                on <- knownOn a
                conclusion <-
                    lookup "--conclusion" (valued a)
                        >>= (`lookup` [("prior", PriorPeriodError), ("current", CurrentPeriodError), ("not-error", NotAnError)])
                ErrorRequest ss on
                    <$> answer "--existed"
                    <*> answer "--obtainable"
                    <*> answer "--reasonable"
                    <*> pure conclusion
            "materiality" : targets -> do
                ts <- NE.nonEmpty (map T.pack targets)
                measures <- traverse measureOf (many "--measure" a)
                factors <- traverse factorOf (many "--factor" a)
                conclusion <-
                    lookup "--conclusion" (valued a)
                        >>= (`lookup` [("material", Material), ("not-material", NotMaterial)])
                pure (MaterialityRequest ts (many "--other" a) measures factors conclusion)
            _ -> Nothing
    fmap (book,) $ case positional a of
        "supersede" : old : rest ->
            ( \content because ->
                OnDecision
                    (SupersedeAssessmentOp (SupersedeAssessmentRequest (T.pack old) (assessment content) because))
            )
                <$> contentOf rest
                <*> required "--because" a
        rest
            | isNothing (text "--because" a) ->
                OnDecision . ProposeAssessmentOp . ProposeAssessmentRequest . assessment <$> contentOf rest
        _ -> Nothing
    where
        standardOf t =
            lookup
                t
                [ ("conceptual-framework", ConceptualFramework)
                , ("ias1", IAS1)
                , ("ias8", IAS8)
                , ("ias16", IAS16)
                , ("ifrs15", IFRS15)
                ]
        measureOf t = case T.splitOn ":" t of
            [name, misstatement, benchmarkName, benchmark] ->
                MeasureRequest name
                    <$> readMaybe (T.unpack misstatement)
                    <*> pure benchmarkName
                    <*> readMaybe (T.unpack benchmark)
            _ -> Nothing
        factorOf t = case T.splitOn ":" t of
            kind : present : note ->
                QualitativeFactor (factorKind kind)
                    <$> lookup present [("yes", True), ("no", False)]
                    <*> pure (T.intercalate ":" note)
            _ -> Nothing
        factorKind k =
            fromMaybe (OtherFactor k) $
                lookup
                    k
                    [ ("turns-profit-into-loss", TurnsProfitIntoLoss)
                    , ("changes-trend", ChangesTrend)
                    , ("fraud", Fraud)
                    , ("legal-violation", LegalViolation)
                    , ("related-party", RelatedParty)
                    , ("earnings-management", EarningsManagement)
                    , ("affects-users-decisions", AffectsUsersDecisions)
                    ]
