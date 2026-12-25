{- | 分岐した系列どうしの競合（設計書 9.3.3 の MG1・MG2）。

競合がある分岐は自動で統合しない。統合 Tx は会計上の判断を含まないためである。
-}
module Domain.Book.Merge.Conflict
    ( Branch (..)
    , divergedBranches
    , sharedRecords
    , bookWideTxs
    )
where

import Data.Foldable (toList)
import Data.List (tails)
import Data.List.NonEmpty (NonEmpty)
import Data.Set (Set)
import Data.UUID.Types (UUID)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book.Transaction
import Domain.Book.TxHistory (TxHistory, ancestorsOf)
import Domain.Event (isBookWide, touchedRecords)
import Domain.Shared.Id (Id, Kind (KTx))


{- | 末端と、すべての末端に共通ではない Tx（末端を含む）。三つ以上の系列では、一部の系列だけが共有する Tx が
それぞれの系列に入る。
-}
data Branch = Branch {
    branchTip :: Id 'KTx
    , branchTxs :: Set (Id 'KTx)
    }
    deriving stock (Eq, Show)


divergedBranches :: TxHistory -> NonEmpty (Id 'KTx) -> [Branch]
divergedBranches txs tips = [Branch tip (own `Set.difference` common) | (tip, own) <- toList histories]
    where
        histories = fmap (\tip -> (tip, ancestorsOf txs tip)) tips
        common = foldr1 Set.intersection (fmap snd histories)


-- | すべての系列に共通ではない Tx か。
isDivergent :: [Branch] -> TxHeader -> Bool
isDivergent branches header = any (Set.member (txId header) . branchTxs) branches


{- | どれか二つの系列の、互いに相手にない Tx が、ともに言及した記録（MG1）。

一方にしかない Tx どうしは、どちらも他方の祖先ではない（並行している）。土台の系列と残りの全体だけを比べると、
残りの系列どうしの競合と、土台がほかの系列と共有する Tx の競合を見落とす。
-}
sharedRecords :: TxHistory -> [Branch] -> Set UUID
sharedRecords txs branches =
    Set.unions
        [ touchedIn (a `Set.difference` b) `Set.intersection` touchedIn (b `Set.difference` a)
        | Branch _ a : rest <- tails branches
        , Branch _ b <- rest
        ]
    where
        touchedIn ids = Set.unions (Map.elems (Map.restrictKeys touched ids))
        touched =
            Map.fromList
                [(txId h, foldMap touchedRecords events) | (h, events) <- txs, isDivergent branches h]


-- | 帳簿全体に効く記録を含む、すべての系列に共通ではない Tx（MG2）。それを持たない系列の末端は、その Tx と並行している。
bookWideTxs :: TxHistory -> Lineage -> [Branch] -> Set (Id 'KTx)
bookWideTxs txs lineage branches =
    Set.fromList [txId h | (h, events) <- txs, isDivergent branches h, any isBookWide events]
        <> contradictedResolutions txs lineage branches


{- | 除外した Tx を、ほかの系列が前提にしている解決 Tx（MG2）。

除外を知らずに、除外された Tx の後に続けた記録と、除外された系列を残すと決めた別の解決が当たる。そのまま統合すると、
前提の記録がない帳簿に続きだけを適用するか、どちらの系列も失う。統合 Tx は判断を含まないので、前提には数えない。
-}
contradictedResolutions :: TxHistory -> Lineage -> [Branch] -> Set (Id 'KTx)
contradictedResolutions txs lineage branches =
    Set.fromList
        [ txId resolution
        | resolution <- inForce
        , Resolves _ _ dropped _ <- [txLink resolution]
        , any (restsOn (txId resolution) (Set.fromList dropped)) premises
        ]
    where
        order = lineageOrder lineage
        excluded = excludedTxs order
        inForce = [h | h <- order, isDivergent branches h, txId h `Set.notMember` excluded]
        premises =
            [ (ancestors, ancestors `Set.difference` excludedTxs (filter ((`Set.member` ancestors) . txId) order))
            | h <- inForce
            , not (isMerge (txLink h))
            , let
                ancestors = ancestorsOf txs (txId h)
            ]
        -- その解決を知らずに（祖先に持たずに）、除外された Tx が効いている帳簿の上に作られた
        restsOn resolution dropped (ancestors, effective) =
            resolution `Set.notMember` ancestors && not (Set.disjoint dropped effective)
        isMerge = \case
            Merges _ _ -> True
            _ -> False
