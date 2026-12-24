{- | 読み取りモデル：契約台帳の一覧（設計書 6.26, FR-CTR-001）。

契約を開始日の順に並べ、取引先の名称と証憑の件数を添える。
有効かどうかは画面が基準日で判定する（'Domain.Contract.isActiveOn'）。
-}
module Query.ContractView
    ( ContractRow (..)
    , contractView
    )
where

import Data.List (sortOn)
import Data.Text (Text)

import Domain.Book.State (BookState, bookContracts, bookCounterparties)
import Domain.Contract
    ( Contract
    , contractContent
    , contractCounterparty
    , contractEvidence
    , contractStartsOn
    , findAllContracts
    )
import Domain.Master.Counterparty (CounterpartyInput (..), counterpartyContent, findCounterparty)


data ContractRow = ContractRow {
    rowContract :: Contract
    , rowCounterpartyName :: Maybe Text
    , rowEvidenceCount :: Int
    }
    deriving stock (Eq, Show)


contractView :: BookState -> [ContractRow]
contractView state =
    sortOn (contractStartsOn . contractContent . rowContract) $
        map rowOf (findAllContracts (bookContracts state))
    where
        rowOf contract =
            ContractRow {
                rowContract = contract
                , rowCounterpartyName =
                    contractCounterparty (contractContent contract)
                        >>= \cp ->
                            counterpartyName . counterpartyContent
                                <$> findCounterparty cp (bookCounterparties state)
                , rowEvidenceCount = length (contractEvidence contract)
                }
