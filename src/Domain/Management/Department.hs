-- | 部門（設計書 6.24.2）。
module Domain.Management.Department
    ( Department
    , departmentId
    , departmentContent
    , departmentClosedOn
    , DepartmentInput (..)
    , createDepartment
    , validateDepartment
    , validateClosing
    , closed
    , isOpenOn
    )
where

import Data.Data (Data)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Domain.Management.Error
import Domain.Management.Tags
import Domain.Shared.Text (isBlank)
import Domain.Shared.Validation (Validation, check)


data DepartmentInput = DepartmentInput {
    departmentCode :: Text
    , departmentName :: Text
    , departmentOpenedOn :: Day
    }
    deriving stock (Data, Eq, Generic, Show)


data Department = Department {
    departmentId :: DepartmentId
    , departmentContent :: DepartmentInput
    , departmentClosedOn :: Maybe Day
    }
    deriving stock (Data, Eq, Generic, Show)


createDepartment :: DepartmentId -> DepartmentInput -> Department
createDepartment i input = Department i input Nothing


validateDepartment :: DepartmentInput -> Validation [ManagementError] ()
validateDepartment input =
    check (not (isBlank (departmentCode input))) BlankDepartmentCode
        *> check (not (isBlank (departmentName input))) BlankDepartmentName


validateClosing :: Day -> Department -> Validation [ManagementError] ()
validateClosing day department =
    check (null (departmentClosedOn department)) (DepartmentAlreadyClosed (departmentId department))
        *> check
            (departmentOpenedOn (departmentContent department) <= day)
            (InvalidDepartmentDates (departmentId department))


closed :: Day -> Department -> Department
closed day department = department {departmentClosedOn = Just day}


-- | 開設日から閉鎖日までの間か。
isOpenOn :: Day -> Department -> Bool
isOpenOn day department =
    departmentOpenedOn (departmentContent department) <= day
        && all (day <=) (departmentClosedOn department)
