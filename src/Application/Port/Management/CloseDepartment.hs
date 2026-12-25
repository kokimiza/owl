-- | 部門の閉鎖（FR-MGT-002）：リクエストとレスポンス（Port）。
module Application.Port.Management.CloseDepartment
    ( CloseDepartmentRequest (..)
    , CloseDepartmentResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)


data CloseDepartmentRequest = CloseDepartmentRequest {
    cdDepartment :: Text
    , cdOn :: Day
    -- ^ この日までは使える
    , cdReason :: Text
    }
    deriving stock (Eq, Show)


newtype CloseDepartmentResponse = CloseDepartmentResponse {responseClosedDepartment :: Text}
    deriving stock (Eq, Show)
