{- | 納税者（設計書 6.18, FR-TXP-*）。

納税者は、法令上の保存義務と納税義務を負う主体である。帳簿・端末・利用者とは別の概念で、帳簿に一つ登録する。
属性（申告の種類・消費税の課税状態・インボイスの登録・会計期間・適用する規則の版など）は課税期間ごとの履歴として持ち、
訂正は新しい記録として前の記録を残す（TP2）。照会は課税期間（または日付）を必ず引数に取り、
現在の属性を過去の課税期間に当てはめる経路を作らない（TP3）。

'Taxpayer' と 'TaxpayerState' の構成子は公開しない。状態を変えられるのは 'decide' が返したイベントの反映だけである。
-}
module Domain.Taxpayer
    ( module Domain.Taxpayer.Profile
    , module Domain.Taxpayer.Method
    , TaxpayerId
    , Jurisdiction (..)
    , TaxpayerInput (..)
    , Taxpayer
    , taxpayerId
    , taxpayerContent
    , findProfile
    , findProfileOn
    , currentProfiles
    , profileHistory
    , methodHistory
    , currentMethods
    , outdatedMethods
    , TaxpayerState
    , emptyTaxpayers
    , findTaxpayer
    , TaxpayerContext (..)
    , TaxpayerCommand (..)
    , TaxpayerEvent (..)
    , TaxpayerError (..)
    , commandOf
    , decide
    , receive
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Foldable (find, traverse_)
import Data.Maybe (fromMaybe, isJust, isNothing)
import GHC.Generics (Generic)

import Domain.LegalRule
    ( Condition
    , RuleSet
    , RuleSetVersion
    , TaxpayerType (..)
    , ruleSetRules
    , unknownConditions
    )
import Domain.Period.FiscalYear (FiscalYearId)
import Domain.Shared.Id
import Domain.Shared.Reason (Reason)
import Domain.Shared.Text (isBlank)
import Domain.Shared.Validation (Validation, check, failure, ok, toEither)
import Domain.Taxpayer.Method
import Domain.Taxpayer.Profile
import Domain.Taxpayer.State


-- * コマンド


-- | 他の集約を読む判断に必要な文脈。
data TaxpayerContext = TaxpayerContext {
    fiscalYearExists :: FiscalYearId -> Bool
    , adoptedRuleSet :: RuleSetVersion -> Maybe RuleSet
    , evidenceExists :: Id 'KEvidence -> Bool
    }


data TaxpayerCommand
    = RegisterTaxpayer TaxpayerId TaxpayerInput
    | RecordPeriodProfile PeriodProfile
    | CorrectPeriodProfile PeriodProfile Reason
    | SelectConsumptionTaxMethod TaxPeriodId MethodSelection
    deriving stock (Data, Eq, Generic, Show)


-- | 記録されたイベントから、記録した操作を組み立て直す。
commandOf :: TaxpayerEvent -> TaxpayerCommand
commandOf = \case
    TaxpayerRegistered i input -> RegisterTaxpayer i input
    PeriodProfileRecorded p -> RecordPeriodProfile p
    PeriodProfileCorrected p r -> CorrectPeriodProfile p r
    ConsumptionTaxMethodSelected m -> SelectConsumptionTaxMethod (methodPeriod m) (methodSelection m)


data TaxpayerError
    = TaxpayerAlreadyRegistered TaxpayerId
    | TaxpayerNotRegistered
    | BlankLegalName
    | BlankBusinessName
    | DuplicateTaxPeriod TaxPeriodId
    | TaxPeriodNotFound TaxPeriodId
    | -- | 課税期間の属性の期間が重なる（TP1）
      OverlappingTaxPeriod TaxPeriodId
    | IndividualPeriodNotCalendarYear TaxPeriodId
    | ExtensionForIndividual TaxPeriodId
    | NegativeExtension TaxPeriodId
    | InvalidBaseAmount TaxPeriodId
    | FiscalYearNotFound FiscalYearId
    | RuleSetNotAdopted RuleSetVersion
    | ElectionEvidenceNotFound (Id 'KEvidence)
    | ProfileUnchanged TaxPeriodId
    | -- | 採用した規則のどれにもない前提への回答
      UnknownCondition Condition
    | -- | 納税者の形態は納税者そのものの属性で、課税期間で切り替えない（6.29.1）。法人化は新しい納税者・帳簿で扱う
      TaxpayerTypeChanged TaxPeriodId
    | -- | 事業をしていない個人の課税期間に、事業者だけの属性がある。または、その逆（FR-TXP-006）
      InconsistentBusinessStatus TaxPeriodId
    deriving stock (Data, Eq, Generic, Show)


decide
    :: TaxpayerContext -> TaxpayerCommand -> TaxpayerState -> Either [TaxpayerError] [TaxpayerEvent]
decide context command (TaxpayerState current) = case command of
    RegisterTaxpayer i input -> case current of
        Just t -> Left [TaxpayerAlreadyRegistered (taxpayerId t)]
        Nothing ->
            toEither $
                [TaxpayerRegistered i input]
                    <$ ( check (not (isBlank (legalName input))) BlankLegalName
                            *> check (not (any isBlank (businessName input))) BlankBusinessName
                       )
    RecordPeriodProfile p -> withTaxpayer \t ->
        toEither $
            [PeriodProfileRecorded p]
                <$ ( check (isNothing (findProfile (profilePeriod p) t)) (DuplicateTaxPeriod (profilePeriod p))
                        *> validateProfile context t p
                   )
    CorrectPeriodProfile p r -> withTaxpayer \t -> case findProfile (profilePeriod p) t of
        Nothing -> Left [TaxPeriodNotFound (profilePeriod p)]
        Just earlier ->
            toEither $
                [PeriodProfileCorrected p r]
                    <$ ( check (earlier /= p) (ProfileUnchanged (profilePeriod p))
                            *> validateProfile context t p
                       )
    SelectConsumptionTaxMethod i selection -> withTaxpayer \t -> case findProfile i t of
        Nothing -> Left [TaxPeriodNotFound i]
        Just p -> selectMethodUnder context p selection
    where
        withTaxpayer k = maybe (Left [TaxpayerNotRegistered]) k current


-- | 課税期間の属性で評価した、計算方式の選択。
selectMethodUnder
    :: TaxpayerContext -> PeriodProfile -> MethodSelection -> Either [TaxpayerError] [TaxpayerEvent]
selectMethodUnder context p selection = do
    set <-
        maybe (Left [RuleSetNotAdopted (profileRules p)]) Right (adoptedRuleSet context (profileRules p))
    toEither $
        [ ConsumptionTaxMethodSelected
            (TaxPeriodMethod (profilePeriod p) selection (evaluateSelection set p selection) (profileRules p))
        ]
            <$ ( traverse_
                    (\e -> check (evidenceExists context e) (ElectionEvidenceNotFound e))
                    (selectionElection selection)
                    *> traverse_
                        (check False . UnknownCondition)
                        (unknownConditions (ruleSetRules set) (selectionAnswers selection))
               )


{- | 届いた記録を判断し直す。

計算方式の評価は、選んだ人が見た属性での計算の写しである。属性の今の値を知らなかったなら（@knewProfile@）、記録された
属性のどれかで同じ記録になればよい。
-}
receive
    :: Bool
    -> TaxpayerContext
    -> TaxpayerEvent
    -> TaxpayerState
    -> Either [TaxpayerError] [TaxpayerEvent]
receive knewProfile context event state = case (event, findTaxpayer state) of
    (ConsumptionTaxMethodSelected m, Just t)
        | not knewProfile ->
            fromMaybe
                (decide context (commandOf event) state)
                ( find
                    (== Right [event])
                    [ selectMethodUnder context (recordedProfile r) (methodSelection m)
                    | r <- profileHistory (methodPeriod m) t
                    ]
                )
    _ -> decide context (commandOf event) state


-- | 属性の自己検証と、他の課税期間・会計年度・規則の組との整合（TP1）。
validateProfile :: TaxpayerContext -> Taxpayer -> PeriodProfile -> Validation [TaxpayerError] ()
validateProfile context t p =
    traverse_ overlapping others
        *> check
            (all (sameForm p) others)
            (TaxpayerTypeChanged i)
        *> check (hasConsistentBusinessStatus p) (InconsistentBusinessStatus i)
        *> check (isCalendarYearPeriod p) (IndividualPeriodNotCalendarYear i)
        *> check (profileFilingExtension p >= 0) (NegativeExtension i)
        *> check
            (profileTaxpayerType p == Corporation || profileFilingExtension p == 0)
            (ExtensionForIndividual i)
        *> check (hasValidBaseAmounts p) (InvalidBaseAmount i)
        *> check (fiscalYearExists context (profileFiscalYear p)) (FiscalYearNotFound (profileFiscalYear p))
        *> check (isJust (adoptedRuleSet context (profileRules p))) (RuleSetNotAdopted (profileRules p))
    where
        i = profilePeriod p
        -- 個人が事業を始める・やめることは課税期間で切り替えられる。法人とは切り替えられない
        sameForm a b = isCorporate a == isCorporate b
        isCorporate = (== Corporation) . profileTaxpayerType
        others = [other | other <- currentProfiles t, profilePeriod other /= i]
        overlapping other
            | overlapsProfile other p = failure [OverlappingTaxPeriod (profilePeriod other)]
            | otherwise = ok ()
