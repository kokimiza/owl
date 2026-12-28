-- | 法令の規則の対象と、対象に当てはまるかの判定（設計書 6.19）。
module Domain.LegalRule.Applicability
    ( TaxpayerType (..)
    , ConsumptionTaxStatus (..)
    , Applicability (..)
    , anyone
    , Subject (..)
    , appliesToSubject
    , appliesToTaxpayer
    )
where

import Data.Data (Data)
import GHC.Generics (Generic)

import Domain.Evidence (AcquisitionMethod, DocumentKind)


-- | 納税者の種類。
data TaxpayerType
    = IndividualBusiness
    | Corporation
    | -- | 事業をしていない個人（FR-TXP-006）。事業者の規則は、どれも当てはめない
      NonBusinessIndividual
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


-- | 消費税の課税状態（課税期間ごとの属性。規則の対象の限定にも使う）。
data ConsumptionTaxStatus
    = TaxableBusiness
    | ExemptBusiness
    | -- | 事業をしていない。免税事業者ではない
      NotInBusiness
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


{- | 限定のある対象は、属性が分かっていて一覧に含まれるときだけ当てはまる。

納税者の種類を限定しない規則は、事業者の規則である。事業をしていない個人には、名指しした規則だけが当てはまる（FR-TXP-006）。
-}
appliesToSubject :: Applicability -> Subject -> Bool
appliesToSubject a s =
    appliesToTaxpayer (forTaxpayers a) (subjectTaxpayer s)
        && within (forDocuments a) (subjectDocument s)
        && within (forAcquisitions a) (subjectAcquisition s)
        && maybe True (\wanted -> subjectConsumptionTax s == Just wanted) (forConsumptionTax a)
    where
        within :: Eq x => [x] -> Maybe x -> Bool
        within [] _ = True
        within allowed known = maybe False (`elem` allowed) known


-- | 規則が限定する納税者の種類に当てはまるか。空なら、事業をしているかどうか分からない納税者まで含めて、事業者に当てはまる。
appliesToTaxpayer :: [TaxpayerType] -> Maybe TaxpayerType -> Bool
appliesToTaxpayer [] taxpayer = taxpayer /= Just NonBusinessIndividual
appliesToTaxpayer named taxpayer = maybe False (`elem` named) taxpayer
