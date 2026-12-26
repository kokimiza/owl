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
    , TaxEvent (..)
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Map.Strict (Map)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Master.Counterparty (CounterpartyId)
import Domain.Shared.Reason (Reason)
import Domain.Shared.Ref (EntityRef)
import Domain.Tax.Assessment
import Domain.Tax.Registration (RegistrationCheck (..), RegistrationStanding (..), standingOn)


data TaxState = TaxState {
    assessments :: !(Map TaxAssessmentId TaxAssessment)
    , bySubject :: !(Map EntityRef [TaxAssessmentId])
    -- ^ 新しい判定が先頭
    , registrationChecks :: ![RegistrationCheck]
    -- ^ 新しい確認が先頭
    }
    deriving stock (Data, Eq, Generic, Show)


emptyTaxState :: TaxState
emptyTaxState = TaxState Map.empty Map.empty []


findTaxAssessment :: TaxAssessmentId -> TaxState -> Maybe TaxAssessment
findTaxAssessment i = Map.lookup i . assessments


-- | すべての税務判定（税務調査向け・専門家向けの出力用。順序は判定 ID の順）。
allTaxAssessments :: TaxState -> [TaxAssessment]
allTaxAssessments = Map.elems . assessments


-- | すべての登録状況の確認（新しい確認が先頭）。
allRegistrationChecks :: TaxState -> [RegistrationCheck]
allRegistrationChecks = registrationChecks


-- | 対象の判定（新しい判定が先頭）。
findTaxAssessmentsOf :: EntityRef -> TaxState -> [TaxAssessment]
findTaxAssessmentsOf ref s = [a | i <- Map.findWithDefault [] ref (bySubject s), Just a <- [Map.lookup i (assessments s)]]


-- | 取引先の登録状況の確認（新しい確認が先頭）。
findRegistrationChecksOf :: CounterpartyId -> TaxState -> [RegistrationCheck]
findRegistrationChecksOf counterparty =
    filter ((== counterparty) . checkCounterparty) . registrationChecks


-- | 最新の確認記録から、取引時点の登録状況を読む。記録がなければ不明。
registrationStandingOn :: Day -> CounterpartyId -> TaxState -> RegistrationStanding
registrationStandingOn day counterparty state = case findRegistrationChecksOf counterparty state of
    latest : _ -> standingOn day latest
    [] -> StandingUnknown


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
    RegistrationChecked c -> s {registrationChecks = c : registrationChecks s}
    where
        insert a st =
            st {
                assessments = Map.insert (taxAssessmentId a) a (assessments st)
                , bySubject =
                    Map.insertWith (<>) (taxSubject (taxAssessmentInput a)) [taxAssessmentId a] (bySubject st)
                }
