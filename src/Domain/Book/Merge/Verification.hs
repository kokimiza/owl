-- | 統合した帳簿の検証（設計書 9.3.3 の MG3）。
module Domain.Book.Merge.Verification
    ( newErrors
    )
where

import Domain.Book (checkBook)
import Domain.Book.Readiness (emptyCheckInputs)
import Domain.Book.State (BookState)
import Domain.Shared.Check


-- | 統合した帳簿の Error の指摘のうち、どの系列の帳簿にもなかったもの（MG3）。
newErrors :: [BookState] -> BookState -> [CheckResult]
newErrors before merged =
    [ mkCheckResult (checkId result) Error fresh
    | result <- checkBook emptyCheckInputs merged
    , checkStatus result == Error
    , let
        fresh = filter (`notElem` knownIn (checkId result)) (checkFindings result)
    , not (null fresh)
    ]
    where
        earlier = concatMap (checkBook emptyCheckInputs) before
        knownIn i = concat [checkFindings r | r <- earlier, checkId r == i]
