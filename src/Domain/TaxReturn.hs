{- | 申告の記録（設計書 6.30）。

いつ・何を・どの報告をもとに申告したかと、帳簿との差異を記録する。訂正申告・更正は元の
申告への参照を持つ新しい記録とし、元の記録は書き換えない（WH3）。記録の誤りは、理由を付けて取り下げ、
正しい内容を新しく記録する。取り下げた記録も残る。
帳簿と申告の差異は、帳簿側の訂正イベントとは別の記録として残る（WH4）。
訂正申告・更正は記録の型だけを持ち、期限や税額の計算は扱わない
（期限は Deadline 6.27、税額は Tax 6.16 の責務）。
-}
module Domain.TaxReturn
    ( TaxReturnId
    , FilingKind (..)
    , FiledTax (..)
    , FilingDifference (..)
    , differenceAmount
    , TaxReturnInput (..)
    , TaxReturn
    , taxReturnIdOf
    , taxReturnInputOf
    , TaxReturnStatus (..)
    , returnStatusOf
    , isStanding
    , returnDifferencesOf
    , returnAmendsOf
    , totalDifference
    , TaxReturnState
    , emptyTaxReturns
    , findTaxReturn
    , findAllTaxReturns
    , standingReturns
    , TaxReturnContext (..)
    , TaxReturnCommand (..)
    , TaxReturnEvent (..)
    , TaxReturnError (..)
    , commandOf
    , decide
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Foldable (traverse_)
import Data.Function (on)
import Data.Map.Strict (Map)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Shared.Id
import Domain.Shared.Money (Currency (..), Money (..), functionalMoney)
import Domain.Shared.Reason (Reason)
import Domain.Shared.Text (isBlank)
import Domain.Shared.Validation (Validation, check, failure, toEither)
import Domain.Taxpayer.Profile (TaxPeriodId)


type TaxReturnId = Id 'KTaxReturn


type ReportId = Id 'KReport


-- | 申告の種類。更正は税務当局によるもので、記録の型だけを持つ。
data FilingKind
    = InitialReturn
    | AmendedReturn
    | CorrectionByAuthority
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


{- | 申告した税目。同じ申告かどうかを税目と課税期間で決めるので、書き方の違いが出ないよう選択肢から選ぶ（WH5）。
税額や期限の計算には使わない。
-}
data FiledTax
    = -- | 所得税及び復興特別所得税
      IncomeTax
    | -- | 消費税及び地方消費税
      ConsumptionTax
    | -- | 法人税・地方法人税
      CorporateTax
    | -- | 住民税（個人・法人）
      ResidentTax
    | -- | 事業税（個人・法人）
      BusinessTax
    | -- | 固定資産税の償却資産
      DepreciableAssetTax
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


-- | 帳簿と申告の差異（項目ごと）。
data FilingDifference = FilingDifference {
    differenceLabel :: Text
    , differenceBookAmount :: Money
    , differenceFiledAmount :: Money
    , differenceNote :: Maybe Text
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 申告額から帳簿額を引いた差異。
differenceAmount :: FilingDifference -> Money
differenceAmount d =
    Money
        (currency (differenceFiledAmount d))
        (minor (differenceFiledAmount d) - minor (differenceBookAmount d))


data TaxReturnInput = TaxReturnInput {
    returnKind :: FilingKind
    , returnTax :: FiledTax
    , returnPeriod :: TaxPeriodId
    , returnFiledOn :: Day
    , returnReport :: Maybe ReportId
    -- ^ 基礎にした報告の版
    , returnAmends :: Maybe TaxReturnId
    -- ^ 訂正・更正の場合は元の申告
    , returnReason :: Maybe Text
    , returnDifferences :: [FilingDifference]
    }
    deriving stock (Data, Eq, Generic, Show)


data TaxReturnStatus
    = StandingReturn
    | -- | 記録の誤りとして取り下げた
      WithdrawnReturn Reason
    deriving stock (Data, Eq, Generic, Show)


data TaxReturn = TaxReturn {
    taxReturnIdOf :: TaxReturnId
    , taxReturnInputOf :: TaxReturnInput
    , returnStatusOf :: TaxReturnStatus
    }
    deriving stock (Data, Eq, Generic, Show)


isStanding :: TaxReturn -> Bool
isStanding = (== StandingReturn) . returnStatusOf


returnDifferencesOf :: TaxReturn -> [FilingDifference]
returnDifferencesOf = returnDifferences . taxReturnInputOf


returnAmendsOf :: TaxReturn -> Maybe TaxReturnId
returnAmendsOf = returnAmends . taxReturnInputOf


-- | 差異の合計（申告額 − 帳簿額）。
totalDifference :: TaxReturn -> Money
totalDifference r =
    functionalMoney (sum (map (minor . differenceAmount) (returnDifferencesOf r)))


newtype TaxReturnState = TaxReturnState (Map TaxReturnId TaxReturn)
    deriving stock (Data, Eq, Generic, Show)


emptyTaxReturns :: TaxReturnState
emptyTaxReturns = TaxReturnState Map.empty


findTaxReturn :: TaxReturnId -> TaxReturnState -> Maybe TaxReturn
findTaxReturn i (TaxReturnState m) = Map.lookup i m


findAllTaxReturns :: TaxReturnState -> [TaxReturn]
findAllTaxReturns (TaxReturnState m) = Map.elems m


-- | 取り下げていない申告。
standingReturns :: TaxReturnState -> [TaxReturn]
standingReturns = filter isStanding . findAllTaxReturns


-- | 申告の判断に必要な、ほかの集約の事実：課税期間の属性が記録されているか、報告が確定しているか。
data TaxReturnContext = TaxReturnContext {
    isPeriodRecorded :: TaxPeriodId -> Bool
    , isReportFinalized :: ReportId -> Bool
    }


data TaxReturnCommand
    = RecordTaxReturn TaxReturnId TaxReturnInput
    | WithdrawTaxReturn TaxReturnId Reason
    deriving stock (Data, Eq, Generic, Show)


data TaxReturnEvent
    = TaxReturnRecorded TaxReturnId TaxReturnInput
    | TaxReturnWithdrawn TaxReturnId Reason
    deriving stock (Data, Eq, Generic, Show)


data TaxReturnError
    = TaxReturnAlreadyRecorded TaxReturnId
    | -- | 申告の期間が、納税者の課税期間として記録されていない
      ReturnPeriodNotRecorded TaxPeriodId
    | -- | 基礎にした報告が、確定した報告にない
      ReturnReportNotFound ReportId
    | -- | 同じ税目・同じ期間の最初の申告が、すでにある
      InitialReturnExists TaxReturnId
    | -- | 元の申告と税目が違う
      AmendmentTaxMismatch TaxReturnId
    | -- | 取り下げた申告への訂正と、二度目の取下げ
      ReturnAlreadyWithdrawn TaxReturnId
    | -- | この申告を訂正した申告が残っている
      ReturnHasAmendment TaxReturnId
    | BlankDifferenceLabel
    | InvalidDifferenceAmount
    | InitialReturnAmends TaxReturnId
    | AmendmentWithoutOriginal TaxReturnId
    | OriginalReturnNotFound TaxReturnId
    | AmendmentPeriodMismatch TaxReturnId
    | AmendmentReasonRequired TaxReturnId
    deriving stock (Data, Eq, Generic, Show)


-- | 記録されたイベントから、記録した操作を組み立て直す。
commandOf :: TaxReturnEvent -> TaxReturnCommand
commandOf = \case
    TaxReturnRecorded i input -> RecordTaxReturn i input
    TaxReturnWithdrawn i reason -> WithdrawTaxReturn i reason


decide
    :: TaxReturnContext -> TaxReturnCommand -> TaxReturnState -> Either [TaxReturnError] [TaxReturnEvent]
decide context command state = case command of
    RecordTaxReturn i input ->
        toEither $
            [TaxReturnRecorded i input]
                <$ ( check (isNothing (findTaxReturn i state)) (TaxReturnAlreadyRecorded i)
                        *> validateInput context input
                        *> validateKind i input state
                   )
    WithdrawTaxReturn i reason ->
        toEither $
            [TaxReturnWithdrawn i reason]
                <$ ( standing i state
                        *> traverse_ (failure . pure . ReturnHasAmendment . taxReturnIdOf) (amendmentsOf i)
                   )
    where
        amendmentsOf i = filter ((== Just i) . returnAmendsOf) (standingReturns state)


-- | 記録があり、取り下げていない。
standing :: TaxReturnId -> TaxReturnState -> Validation [TaxReturnError] ()
standing i state = case findTaxReturn i state of
    Nothing -> failure [OriginalReturnNotFound i]
    Just r -> check (isStanding r) (ReturnAlreadyWithdrawn i)


validateInput :: TaxReturnContext -> TaxReturnInput -> Validation [TaxReturnError] ()
validateInput context input =
    check (isPeriodRecorded context (returnPeriod input)) (ReturnPeriodNotRecorded (returnPeriod input))
        *> traverse_
            (\report -> check (isReportFinalized context report) (ReturnReportNotFound report))
            (returnReport input)
        *> check (all (not . isBlank . differenceLabel) (returnDifferences input)) BlankDifferenceLabel
        *> check (all validAmount (returnDifferences input)) InvalidDifferenceAmount
    where
        validAmount d = all ((== JPY) . currency) [differenceBookAmount d, differenceFiledAmount d]


-- | 最初の申告は一つだけで、訂正・更正は、同じ税目・同じ期間の元の申告と、理由を持つ。
validateKind :: TaxReturnId -> TaxReturnInput -> TaxReturnState -> Validation [TaxReturnError] ()
validateKind i input state = case (returnKind input, returnAmends input) of
    (InitialReturn, Just _) -> failure [InitialReturnAmends i]
    (InitialReturn, Nothing) -> traverse_ (failure . pure . InitialReturnExists . taxReturnIdOf) sameInitial
    (_, Nothing) -> failure [AmendmentWithoutOriginal i]
    (_, Just originalId) -> case findTaxReturn originalId state of
        Nothing -> failure [OriginalReturnNotFound originalId]
        Just original ->
            check (((==) `on` returnPeriod) (taxReturnInputOf original) input) (AmendmentPeriodMismatch i)
                *> check (((==) `on` returnTax) (taxReturnInputOf original) input) (AmendmentTaxMismatch i)
                *> standing originalId state
                *> check (any (not . isBlank) (returnReason input)) (AmendmentReasonRequired i)
    where
        sameInitial =
            [ r
            | r <- standingReturns state
            , let
                known = taxReturnInputOf r
            , returnKind known == InitialReturn
            , ((==) `on` returnTax) known input
            , ((==) `on` returnPeriod) known input
            ]


applyEvent :: TaxReturnState -> TaxReturnEvent -> TaxReturnState
applyEvent (TaxReturnState m) = \case
    TaxReturnRecorded i input -> TaxReturnState (Map.insert i (TaxReturn i input StandingReturn) m)
    TaxReturnWithdrawn i reason ->
        TaxReturnState (Map.adjust (\r -> r {returnStatusOf = WithdrawnReturn reason}) i m)
