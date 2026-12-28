{- | 申告の記録の照会（FR-AMD-004、設計書 6.30）。

申告ごとに、記録した Tx と、それを訂正した申告を示す。取り下げた記録も、理由とともに示す。
-}
module Query.TaxReturnView
    ( TaxReturnView (..)
    , taxReturnViews
    )
where

import Data.List (sortOn)

import Data.Map.Strict qualified as Map

import Domain.Book (BookState, TxHeader (..), bookTaxReturns)
import Domain.Event (DomainEvent (TaxReturnEvent))
import Domain.TaxReturn
import Query.Traceability (TxRef (..))


data TaxReturnView = TaxReturnView {
    viewReturn :: TaxReturn
    , viewAmendedBy :: [TaxReturnId]
    -- ^ これを訂正した、取り下げていない申告
    , viewReturnRecordedIn :: Maybe TxRef
    }
    deriving stock (Eq, Show)


-- | すべての申告の記録（提出日・識別子の順）。
taxReturnViews :: [(TxHeader, [DomainEvent])] -> BookState -> [TaxReturnView]
taxReturnViews history state =
    [ TaxReturnView r (Map.findWithDefault [] i amendments) (Map.lookup i recorded)
    | r <-
        sortOn (\r -> (returnFiledOn (taxReturnInputOf r), taxReturnIdOf r)) (findAllTaxReturns returns)
    , let
        i = taxReturnIdOf r
    ]
    where
        returns = bookTaxReturns state
        amendments =
            Map.fromListWith
                (flip (<>))
                [(original, [taxReturnIdOf r]) | r <- standingReturns returns, Just original <- [returnAmendsOf r]]
        recorded =
            Map.fromList
                [ (i, TxRef (txId header) (txRecordedAt header) (txActor header))
                | (header, events) <- history
                , TaxReturnEvent (TaxReturnRecorded i _) <- events
                ]
