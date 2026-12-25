-- | 部門の登録（FR-MGT-002）：リクエストとレスポンス（Port）。
module Application.Port.Management.RegisterDepartment
    ( RegisterDepartmentRequest (..)
    , RegisterDepartmentResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)


data RegisterDepartmentRequest = RegisterDepartmentRequest {
    dpCode :: Text
    , dpName :: Text
    , dpOpenedOn :: Day
    }
    deriving stock (Eq, Show)


newtype RegisterDepartmentResponse = RegisterDepartmentResponse {responseDepartment :: Text}
    deriving stock (Eq, Show)
