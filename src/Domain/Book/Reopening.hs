{- | 申告済みの期間の締めの再開（FR-AMD-004、設計書 6.30.4）。

再開は禁止しない。申告した数字の元になった記録が変わりうるので、申告済みであることを知った上での再開かだけを確かめる。
申告の記録・課税期間・締めの三つの集約にまたがるので、どの集約にも置かない。
-}
module Domain.Book.Reopening
    ( findReturnsCovering
    , confirmReopening
    )
where

import Data.List.NonEmpty (nonEmpty)

import Domain.Book.Command (BookError (ReopensFiledPeriod))
import Domain.Book.State (BookState, bookClosings, bookTaxReturns, bookTaxpayer)
import Domain.Closing (CloseId, closeCoverage, findClose)
import Domain.Shared.DateRange (rangeEnd, rangeStart)
import Domain.TaxReturn (TaxReturn, returnPeriod, standingReturns, taxReturnInputOf)
import Domain.Taxpayer (findProfile, findTaxpayer, profileRange)


-- | 締めの期間と重なる課税期間の、取り下げていない申告。
findReturnsCovering :: CloseId -> BookState -> [TaxReturn]
findReturnsCovering i state =
    [ r
    | closed <- maybe [] (pure . closeCoverage) (findClose i (bookClosings state))
    , r <- standingReturns (bookTaxReturns state)
    , any (overlaps closed) (rangeOf r)
    ]
    where
        rangeOf r =
            profileRange
                <$> (findProfile (returnPeriod (taxReturnInputOf r)) =<< findTaxpayer (bookTaxpayer state))
        overlaps a b = rangeStart a <= rangeEnd b && rangeStart b <= rangeEnd a


-- | 締め @i@ の再開を進めてよいか。@acknowledged@ は、申告済みであることを知って再開すると答えたか。
confirmReopening :: Bool -> CloseId -> BookState -> Either [BookError] ()
confirmReopening acknowledged i state = case nonEmpty (findReturnsCovering i state) of
    Just returns | not acknowledged -> Left [ReopensFiledPeriod returns]
    _ -> Right ()
