-- | 法令の規則の対象と、対象に当てはまるかの判定（設計書 6.19）。
module Domain.LegalRule.Applicability
    ( TaxpayerType (..)
    , ConsumptionTaxStatus (..)
    , Applicability (..)
    , anyone
    , Subject (..)
    , appliesToSubject
    )
where

import Data.Data (Data)
import GHC.Generics (Generic)

import Domain.Evidence (AcquisitionMethod, DocumentKind)


-- | 納税者の種類。
data TaxpayerType = IndividualBusiness | Corporation
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


-- | 消費税の課税状態（課税期間ごとの属性。規則の対象の限定にも使う）。
data ConsumptionTaxStatus = TaxableBusiness | ExemptBusiness
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


-- | 規則の対象。空のリストは「限定しない」。
data Applicability = Applicability {
    forTaxpayers :: [TaxpayerType]
    , forDocuments :: [DocumentKind]
    , forAcquisitions :: [AcquisitionMethod]
    , forConsumptionTax :: Maybe ConsumptionTaxStatus
    -- ^ 消費税の課税状態による限定。'Nothing' なら限定しない。
    }
    deriving stock (Data, Eq, Generic, Show)


anyone :: Applicability
anyone = Applicability [] [] [] Nothing


-- | 規則を当てはめる対象の属性。分からない属性は 'Nothing'（限定のある規則には当てはまらない）。
data Subject = Subject {
    subjectTaxpayer :: Maybe TaxpayerType
    , subjectDocument :: Maybe DocumentKind
    , subjectAcquisition :: Maybe AcquisitionMethod
    , subjectConsumptionTax :: Maybe ConsumptionTaxStatus
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 限定のある対象は、属性が分かっていて一覧に含まれるときだけ当てはまる。
appliesToSubject :: Applicability -> Subject -> Bool
appliesToSubject a s =
    within (forTaxpayers a) (subjectTaxpayer s)
        && within (forDocuments a) (subjectDocument s)
        && within (forAcquisitions a) (subjectAcquisition s)
        && maybe True (\wanted -> subjectConsumptionTax s == Just wanted) (forConsumptionTax a)
    where
        within :: Eq x => [x] -> Maybe x -> Bool
        within [] _ = True
        within allowed known = maybe False (`elem` allowed) known
