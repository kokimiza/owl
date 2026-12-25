-- | 分析軸とその値（設計書 6.24.1）。値は軸を通してだけ加え・変える。
module Domain.Management.Dimension
    ( Dimension
    , dimensionId
    , dimensionName
    , dimensionValues
    , dimensionStatus
    , DimensionStatus (..)
    , DimensionValue (..)
    , createDimension
    , validateNewValue
    , validateChangedValue
    , validateDeactivation
    , withValue
    , deactivated
    , isValueUsableOn
    )
where

import Data.Data (Data)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Management.Error
import Domain.Management.Tags
import Domain.Shared.Reason (Reason)
import Domain.Shared.Text (isBlank)
import Domain.Shared.Validation (Validation, check)


data DimensionStatus = DimensionActive | DimensionInactive Reason
    deriving stock (Data, Eq, Generic, Show)


data DimensionValue = DimensionValue {
    valueId :: DimensionValueId
    , valueCode :: Text
    , valueName :: Text
    , validFrom :: Day
    , validTo :: Maybe Day
    }
    deriving stock (Data, Eq, Generic, Show)


data Dimension = Dimension {
    dimensionId :: DimensionId
    , dimensionName :: Text
    , dimensionValues :: Map DimensionValueId DimensionValue
    , dimensionStatus :: DimensionStatus
    }
    deriving stock (Data, Eq, Generic, Show)


createDimension :: DimensionId -> Text -> Dimension
createDimension i name = Dimension i name Map.empty DimensionActive


validateNewValue :: DimensionValue -> Dimension -> Validation [ManagementError] ()
validateNewValue value dimension =
    validateValue value
        *> check
            (Map.notMember (valueId value) (dimensionValues dimension))
            (DuplicateDimensionValueId (dimensionId dimension) (valueId value))
        *> validateValueCode value dimension


validateChangedValue :: DimensionValue -> Dimension -> Validation [ManagementError] ()
validateChangedValue value dimension =
    check
        (Map.member (valueId value) (dimensionValues dimension))
        (DimensionValueNotFound (dimensionId dimension) (valueId value))
        *> validateValue value
        *> validateValueCode value dimension


validateValue :: DimensionValue -> Validation [ManagementError] ()
validateValue value =
    check (not (isBlank (valueCode value))) BlankDimensionValueCode
        *> check (not (isBlank (valueName value))) BlankDimensionValueName
        *> check (all (validFrom value <=) (validTo value)) (InvalidDimensionValueDates (valueId value))


-- | コードは軸の中で、ほかの値と重ならない。
validateValueCode :: DimensionValue -> Dimension -> Validation [ManagementError] ()
validateValueCode value dimension =
    check
        (all ((/= valueCode value) . valueCode) (Map.delete (valueId value) (dimensionValues dimension)))
        (DuplicateDimensionValueCode (dimensionId dimension) (valueCode value))


validateDeactivation :: Dimension -> Validation [ManagementError] ()
validateDeactivation dimension =
    check
        (dimensionStatus dimension == DimensionActive)
        (DimensionAlreadyInactive (dimensionId dimension))


-- | 値を加える（同じ識別子の値があれば置き換える）。
withValue :: DimensionValue -> Dimension -> Dimension
withValue value dimension =
    dimension {dimensionValues = Map.insert (valueId value) value (dimensionValues dimension)}


deactivated :: Reason -> Dimension -> Dimension
deactivated reason dimension = dimension {dimensionStatus = DimensionInactive reason}


-- | その日の明細に割り当てられる値か（MG3）。軸が使用停止なら、どの値も割り当てられない。
isValueUsableOn :: Day -> DimensionValueId -> Dimension -> Bool
isValueUsableOn day value dimension =
    dimensionStatus dimension == DimensionActive
        && any isValid (Map.lookup value (dimensionValues dimension))
    where
        isValid v = validFrom v <= day && all (day <=) (validTo v)
