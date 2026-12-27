-- | 納税者の集約の状態・イベントと、その中の検索。
module Domain.Taxpayer.State
    ( TaxpayerId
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
    , evaluateSelection
    , TaxpayerState (..)
    , emptyTaxpayers
    , findTaxpayer
    , TaxpayerEvent (..)
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Foldable (find, toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map

import Domain.LegalRule (RuleSet, RuleSetVersion)
import Domain.Shared.DateRange (containsDay)
import Domain.Shared.Id
import Domain.Shared.Reason (Reason)
import Domain.Taxpayer.Method
import Domain.Taxpayer.Profile


type TaxpayerId = Id 'KTaxpayer


-- | 税法の管轄。初期は日本だけ。
data Jurisdiction = JP
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


data TaxpayerInput = TaxpayerInput {
    legalName :: Text
    , businessName :: Maybe Text
    , jurisdiction :: Jurisdiction
    }
    deriving stock (Data, Eq, Generic, Show)


data Taxpayer = Taxpayer {
    storedTaxpayerId :: TaxpayerId
    , storedContent :: TaxpayerInput
    , storedProfiles :: Map TaxPeriodId (NonEmpty ProfileRecord)
    -- ^ 新しい記録が先頭
    , storedMethods :: Map TaxPeriodId (NonEmpty TaxPeriodMethod)
    -- ^ 新しい記録が先頭
    }
    deriving stock (Data, Eq, Generic, Show)


taxpayerId :: Taxpayer -> TaxpayerId
taxpayerId = storedTaxpayerId


taxpayerContent :: Taxpayer -> TaxpayerInput
taxpayerContent = storedContent


-- | 課税期間の現在の属性（訂正後のもの）。
findProfile :: TaxPeriodId -> Taxpayer -> Maybe PeriodProfile
findProfile i = fmap (recordedProfile . NonEmpty.head) . Map.lookup i . storedProfiles


-- | 日付を含む課税期間の現在の属性。
findProfileOn :: Day -> Taxpayer -> Maybe PeriodProfile
findProfileOn d t =
    find (\p -> containsDay (profileRange p) d) (currentProfiles t)


-- | 各課税期間の現在の属性。
currentProfiles :: Taxpayer -> [PeriodProfile]
currentProfiles = map (recordedProfile . NonEmpty.head) . Map.elems . storedProfiles


-- | 課税期間の属性の履歴（新しい記録が先頭）。
profileHistory :: TaxPeriodId -> Taxpayer -> [ProfileRecord]
profileHistory i = maybe [] toList . Map.lookup i . storedProfiles


-- | 課税期間の計算方式の履歴（新しい記録が先頭）。
methodHistory :: TaxPeriodId -> Taxpayer -> [TaxPeriodMethod]
methodHistory i = maybe [] toList . Map.lookup i . storedMethods


-- | 各課税期間で、いま採用している計算方式。
currentMethods :: Taxpayer -> [TaxPeriodMethod]
currentMethods = map NonEmpty.head . Map.elems . storedMethods


{- | 今の属性で評価し直すと、適用可否が変わる計算方式の課税期間（設計書 6.18.2）。

評価は、選んだ時点の属性での計算を写したもので、属性を訂正しても書き換えない。選び直せば、今の属性での評価になる。
-}
outdatedMethods :: (RuleSetVersion -> Maybe RuleSet) -> Taxpayer -> [TaxPeriodId]
outdatedMethods ruleSetOf taxpayer =
    [ methodPeriod method
    | method <- currentMethods taxpayer
    , Just profile <- [findProfile (methodPeriod method) taxpayer]
    , Just set <- [ruleSetOf (profileRules profile)]
    , evaluateSelection set profile (methodSelection method) /= methodEligibility method
    ]


-- | 選んだ方式と前提への回答を、課税期間の属性で評価する。
evaluateSelection :: RuleSet -> PeriodProfile -> MethodSelection -> MethodEligibility
evaluateSelection set profile selection =
    assessMethod set profile (selectionAnswers selection) (selectedMethod selection)


newtype TaxpayerState = TaxpayerState (Maybe Taxpayer)
    deriving stock (Data, Eq, Generic, Show)


emptyTaxpayers :: TaxpayerState
emptyTaxpayers = TaxpayerState Nothing


findTaxpayer :: TaxpayerState -> Maybe Taxpayer
findTaxpayer (TaxpayerState t) = t


data TaxpayerEvent
    = TaxpayerRegistered TaxpayerId TaxpayerInput
    | PeriodProfileRecorded PeriodProfile
    | PeriodProfileCorrected PeriodProfile Reason
    | ConsumptionTaxMethodSelected TaxPeriodMethod
    deriving stock (Data, Eq, Generic, Show)


applyEvent :: TaxpayerState -> TaxpayerEvent -> TaxpayerState
applyEvent (TaxpayerState current) = \case
    TaxpayerRegistered i input -> TaxpayerState (Just (Taxpayer i input Map.empty Map.empty))
    PeriodProfileRecorded p -> on \t ->
        t {storedProfiles = Map.insert (profilePeriod p) (ProfileRecord p Nothing :| []) (storedProfiles t)}
    PeriodProfileCorrected p r ->
        on \t ->
            t {
                storedProfiles =
                    Map.adjust (NonEmpty.cons (ProfileRecord p (Just r))) (profilePeriod p) (storedProfiles t)
                }
    ConsumptionTaxMethodSelected m ->
        on \t ->
            t {
                storedMethods = Map.alter (Just . chosen m) (methodPeriod m) (storedMethods t)
                }
    where
        on f = TaxpayerState (fmap f current)
        -- 今と同じ選択は、履歴に足さない
        chosen m = \case
            Just kept | NonEmpty.head kept == m -> kept
            Just kept -> NonEmpty.cons m kept
            Nothing -> m :| []
