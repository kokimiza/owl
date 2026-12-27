-- | 課税期間の識別子。納税者の属性のほか、検査の該当事項からも指す。
module Domain.Shared.TaxPeriod
    ( TaxPeriodId
    , mkTaxPeriodId
    , taxPeriodText
    )
where

import Data.Data (Data)
import Data.Text (Text)
import GHC.Generics (Generic)

import Data.Text qualified as T

import Domain.Shared.Text (isBlank)


-- | 課税期間の識別子（例：@TP2027@）。空でない文字列。
newtype TaxPeriodId = TaxPeriodId Text
    deriving stock (Data, Eq, Generic, Ord, Show)


mkTaxPeriodId :: Text -> Maybe TaxPeriodId
mkTaxPeriodId t
    | isBlank t = Nothing
    | otherwise = Just (TaxPeriodId (T.strip t))


taxPeriodText :: TaxPeriodId -> Text
taxPeriodText (TaxPeriodId t) = t
