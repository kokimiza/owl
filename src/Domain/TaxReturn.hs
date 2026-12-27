{- | 申告の記録（設計書 6.30）。

いつ・何を申告したかと、帳簿との差異を記録する。訂正申告・更正は元の
申告への参照を持つ新しい記録とし、元の記録は書き換えない（WH3）。
帳簿と申告の差異は、帳簿側の訂正イベントとは別の記録として残る（WH4）。
訂正申告・更正は記録の型だけを持ち、期限や税額の計算は扱わない
（期限は Deadline 6.27、税額は Tax 6.16 の責務）。
-}
module Domain.TaxReturn
    ( TaxReturnId
    , FilingKind (..)
    , FilingDifference (..)
    , differenceAmount
    , TaxReturnInput (..)
    , TaxReturn
    , taxReturnIdOf
    , taxReturnInputOf
    , returnDifferencesOf
    , returnAmendsOf
    , totalDifference
    , TaxReturnState
    , emptyTaxReturns
    , findTaxReturn
    , findAllTaxReturns
    , returnsForPeriod
    , TaxReturnCommand (..)
    , TaxReturnEvent (..)
    , TaxReturnError (..)
    , commandOf
    , decide
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Map.Strict (Map)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Shared.Id
import Domain.Shared.Money (Currency (..), Money (..), functionalMoney)
import Domain.Shared.Text (isBlank)
import Domain.Shared.Validation (check, toEither)
import Domain.Taxpayer.Profile (TaxPeriodId)


type TaxReturnId = Id 'KTaxReturn


-- | 申告の種類。更正は税務当局によるもので、記録の型だけを持つ。
data FilingKind
    = InitialReturn
    | AmendedReturn
    | CorrectionByAuthority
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
    , returnKindLabel :: Text
    -- ^ 申告の種類の表示（例：所得税の確定申告）。規則データ側の識別子に寄せる
    , returnPeriod :: TaxPeriodId
    , returnFiledOn :: Day
    , returnAmends :: Maybe TaxReturnId
    -- ^ 訂正・更正の場合は元の申告
    , returnReason :: Maybe Text
    , returnDifferences :: [FilingDifference]
    }
    deriving stock (Data, Eq, Generic, Show)


data TaxReturn = TaxReturn {
    taxReturnIdOf :: TaxReturnId
    , taxReturnInputOf :: TaxReturnInput
    }
    deriving stock (Data, Eq, Generic, Show)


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


returnsForPeriod :: TaxPeriodId -> TaxReturnState -> [TaxReturn]
returnsForPeriod period =
    filter ((== period) . returnPeriod . taxReturnInputOf) . findAllTaxReturns


data TaxReturnCommand
    = RecordTaxReturn TaxReturnId TaxReturnInput
    deriving stock (Data, Eq, Generic, Show)


data TaxReturnEvent
    = TaxReturnRecorded TaxReturnId TaxReturnInput
    deriving stock (Data, Eq, Generic, Show)


data TaxReturnError
    = TaxReturnAlreadyRecorded TaxReturnId
    | BlankReturnKindLabel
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
commandOf (TaxReturnRecorded i input) = RecordTaxReturn i input


decide :: TaxReturnCommand -> TaxReturnState -> Either [TaxReturnError] [TaxReturnEvent]
decide (RecordTaxReturn i input) state =
    toEither $
        [TaxReturnRecorded i input]
            <$ ( check (isNothing (findTaxReturn i state)) (TaxReturnAlreadyRecorded i)
                    *> check (not (isBlank (returnKindLabel input))) BlankReturnKindLabel
                    *> check
                        (all (not . isBlank . differenceLabel) (returnDifferences input))
                        BlankDifferenceLabel
                    *> check
                        (all validAmount (returnDifferences input))
                        InvalidDifferenceAmount
                    *> kindChecks
               )
    where
        validAmount d =
            currency (differenceBookAmount d) == JPY
                && currency (differenceFiledAmount d) == JPY
        kindChecks = case returnKind input of
            InitialReturn ->
                check (isNothing (returnAmends input)) (InitialReturnAmends i)
            _ -> case returnAmends input of
                Nothing -> check False (AmendmentWithoutOriginal i)
                Just originalId -> case findTaxReturn originalId state of
                    Nothing -> check False (OriginalReturnNotFound originalId)
                    Just original ->
                        check
                            (returnPeriod (taxReturnInputOf original) == returnPeriod input)
                            (AmendmentPeriodMismatch i)
                            *> check
                                (maybe False (not . isBlank) (returnReason input))
                                (AmendmentReasonRequired i)
                            *> check (isJust (returnReason input)) (AmendmentReasonRequired i)


applyEvent :: TaxReturnState -> TaxReturnEvent -> TaxReturnState
applyEvent (TaxReturnState m) = \case
    TaxReturnRecorded i input -> TaxReturnState (Map.insert i (TaxReturn i input) m)
