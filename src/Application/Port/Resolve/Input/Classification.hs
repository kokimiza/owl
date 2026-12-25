-- | 明細の分類（拠点・部門・利用者の分析軸）の指定（Port。FR-MGT-001）。
module Application.Port.Resolve.Input.Classification
    ( AxisRequest (..)
    , resolveAxis
    , TagRequest (..)
    , resolveAxisValues
    , resolveLineTags
    )
where

import Data.List (group, sort)
import Data.Text (Text)

import Application.Port.Resolve.Error
import Application.Port.Resolve.Reference (resolveDimension, resolveDimensionValue, resolveOffice)
import Application.Port.Resolve.Value (resolveDepartment)
import Domain.Book (BookState, bookManagement, bookOffices)
import Domain.Management.Tags
import Domain.Shared.Validation (failure, toEither)


-- | 軸。利用者の分析軸は、名前か短縮 ID（@DIM-@）で指定する。
data AxisRequest = OfficeAxisRequest | DepartmentAxisRequest | DimensionAxisRequest Text
    deriving stock (Eq, Show)


-- | 軸と、その軸に割り当てる値（拠点は短縮 ID、部門と分析軸の値はコード・名称・短縮 ID）。
data TagRequest = TagRequest {
    tagAxis :: AxisRequest
    , tagValue :: Text
    }
    deriving stock (Eq, Show)


resolveAxis :: BookState -> AxisRequest -> Either [RequestError] Axis
resolveAxis state = \case
    OfficeAxisRequest -> Right OfficeAxis
    DepartmentAxisRequest -> Right DepartmentAxis
    DimensionAxisRequest text -> CustomAxis <$> resolveDimension (bookManagement state) text


resolveAxisValue :: BookState -> TagRequest -> Either [RequestError] AxisValue
resolveAxisValue state (TagRequest axis text) = case axis of
    OfficeAxisRequest -> OfficeValue <$> resolveOffice (bookOffices state) text
    DepartmentAxisRequest -> DepartmentValue <$> resolveDepartment (bookManagement state) text
    DimensionAxisRequest name -> do
        dimension <- resolveDimension (bookManagement state) name
        CustomValue dimension <$> resolveDimensionValue (bookManagement state) dimension text


-- | 一つの明細への割当。同じ軸を二度指定していれば、どちらを使うかを決めずに拒否する。
resolveAxisValues :: BookState -> [TagRequest] -> Resolving [AxisValue]
resolveAxisValues state requests =
    case toEither (traverse (\r -> (r,) <$> resolved (resolveAxisValue state r)) requests) of
        Left problems -> failure problems
        Right found
            | null (repeated found) -> pure (map snd found)
            | otherwise ->
                failure [RepeatedAxis (tagValue r) | (r, value) <- found, axisOf value `elem` repeated found]
    where
        repeated found = [axis | axis : _ : _ <- group (sort (map (axisOf . snd) found))]


-- | 分類のない明細に、指定した割当を付ける。
resolveLineTags :: BookState -> [TagRequest] -> Resolving LineTags
resolveLineTags state = fmap (foldr withAxisValue emptyLineTags) . resolveAxisValues state
