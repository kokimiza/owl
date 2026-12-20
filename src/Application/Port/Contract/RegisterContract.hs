-- | 契約の登録（FR-CTR-001）：リクエストとレスポンス（Port）。
module Application.Port.Contract.RegisterContract
    ( RegisterContractRequest (..)
    , RegisterContractResponse (..)
    )
where

import Data.Text (Text)

import Application.Port.Contract.Input (ContractContentInput)


newtype RegisterContractRequest = RegisterContractRequest {rcContractContent :: ContractContentInput}
    deriving stock (Eq, Show)


newtype RegisterContractResponse = RegisterContractResponse {responseContract :: Text}
    deriving stock (Eq, Show)
