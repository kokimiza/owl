-- | 税務判定の集約の状態・イベントと、その中の検索。
module Domain.Tax.State
    ( TaxState (..)
    , emptyTaxState
    , findTaxAssessment
    , allTaxAssessments
    , allRegistrationChecks
    , findTaxAssessmentsOf
    , findRegistrationChecksOf
    , registrationStandingOn
    , withEachCheckOf
    , TaxEvent (..)
    , applyEvent
    )
where

import Data.Data (Data)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Master.Counterparty (CounterpartyId)
import Domain.Shared.Reason (Reason)
import Domain.Shared.Ref (EntityRef)
import Domain.Tax.Assessment
import Domain.Tax.Registration
    ( RegistrationCheck (..)
    , RegistrationCheckId
    , RegistrationStanding (..)
    , standingOn
    )


data TaxState = TaxState {
    assessments :: !(Map TaxAssessmentId TaxAssessment)
    , bySubject :: !(Map EntityRef (Set TaxAssessmentId))
    , registrationChecks :: !(Map RegistrationCheckId RegistrationCheck)
    }
    deriving stock (Data, Eq, Generic, Show)


emptyTaxState :: TaxState
emptyTaxState = TaxState Map.empty Map.empty Map.empty


findTaxAssessment :: TaxAssessmentId -> TaxState -> Maybe TaxAssessment
findTaxAssessment i = Map.lookup i . assessments


-- | すべての税務判定（税務調査向け・専門家向けの出力用。順序は判定 ID の順）。
allTaxAssessments :: TaxState -> [TaxAssessment]
allTaxAssessments = Map.elems . assessments


-- | すべての登録状況の確認（確かめた時刻の新しい順。同じ時刻なら識別子の順）。
allRegistrationChecks :: TaxState -> [RegistrationCheck]
allRegistrationChecks = sortOn (\c -> Down (checkCheckedAt c, checkId c)) . Map.elems . registrationChecks


-- | 対象の判定（判定した時刻の新しい順。同じ時刻なら識別子の順）。
findTaxAssessmentsOf :: EntityRef -> TaxState -> [TaxAssessment]
findTaxAssessmentsOf ref s =
    sortOn
        (\a -> Down (taxAssessmentEvaluatedAt a, taxAssessmentId a))
        (Map.elems (Map.restrictKeys (assessments s) (Map.findWithDefault Set.empty ref (bySubject s))))


-- | 取引先の登録状況の確認（確かめた時刻の新しい順）。
findRegistrationChecksOf :: CounterpartyId -> TaxState -> [RegistrationCheck]
findRegistrationChecksOf counterparty =
    filter ((== counterparty) . checkCounterparty) . allRegistrationChecks


-- | 最新の確認記録から、取引時点の登録状況を読む。記録がなければ不明。
registrationStandingOn :: Day -> CounterpartyId -> TaxState -> RegistrationStanding
registrationStandingOn day counterparty state = case findRegistrationChecksOf counterparty state of
    latest : _ -> standingOn day latest
    [] -> StandingUnknown


{- | 取引先の登録状況の、それぞれの確認だけがあるときの状態と、一つもないときの状態。

判定した人が見た確認は、このどれかの最新のものである。
-}
withEachCheckOf :: CounterpartyId -> TaxState -> [TaxState]
withEachCheckOf counterparty state =
    [state {registrationChecks = only c} | c <- findRegistrationChecksOf counterparty state]
        <> [state {registrationChecks = others}]
    where
        others = Map.filter ((/= counterparty) . checkCounterparty) (registrationChecks state)
        only c = Map.insert (checkId c) c others


data TaxEvent
    = TaxAssessed TaxAssessment
    | -- | 新しい判定と、置き換えた判定・理由
      TaxReassessed TaxAssessment TaxAssessmentId Reason
    | RegistrationChecked RegistrationCheck
    deriving stock (Data, Eq, Generic, Show)


applyEvent :: TaxState -> TaxEvent -> TaxState
applyEvent s = \case
    TaxAssessed a -> insert a s
    TaxReassessed a previous r ->
        insert
            a
            s {
                assessments =
                    Map.adjust (\old -> old {storedStatus = Superseded (taxAssessmentId a) r}) previous (assessments s)
                }
    RegistrationChecked c -> s {registrationChecks = Map.insert (checkId c) c (registrationChecks s)}
    where
        insert a st =
            st {
                assessments = Map.insert (taxAssessmentId a) a (assessments st)
                , bySubject =
                    Map.insertWith
                        (<>)
                        (taxSubject (taxAssessmentInput a))
                        (Set.singleton (taxAssessmentId a))
                        (bySubject st)
                }
