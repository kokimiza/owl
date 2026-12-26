-- | 報告書の表示行（設計書 6.12）。寄与明細は持たない（'Domain.Reporting.Breakdown'）。
module Domain.Reporting.Figure
    ( Figure (..)
    , figureLine
    , figureWithDescendants
    , DerivedLine (..)
    , derivedKey
    , derivedLabel
    , derivedLineOf
    )
where

import Data.Data (Data)
import Data.List (find)
import Data.Text (Text)
import GHC.Generics (Generic)

import Domain.Book.Account (AccountId)
import Domain.Decision (DecisionId)
import Domain.Reporting.Error
import Domain.Shared.Money (Money)


data Figure = Figure {
    figureKey :: Text
    , figureLabel :: Text
    , figureAmount :: Money
    , figureDebit :: Money
    , figureCredit :: Money
    , figureChildren :: [Figure]
    , figureAccount :: Maybe AccountId
    -- ^ 科目の行なら科目。導出した行（繰越利益など）は Nothing。
    , figureEffects :: [(DecisionId, Money)]
    -- ^ 修正再表示・遡及適用で加えた期間別影響額（6.17.8）。表示行の側に揃えた符号。
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 科目ではなく、損益の集計から導く行。
data DerivedLine
    = -- | 損益計算書の当期純損益
      NetProfit
    | -- | 貸借対照表の、期首までの利益
      RetainedEarnings
    | -- | 貸借対照表の、当期の利益
      CurrentProfit
    deriving stock (Bounded, Enum, Eq, Show)


derivedKey :: DerivedLine -> Text
derivedKey = \case
    NetProfit -> "net-profit"
    RetainedEarnings -> "retained-earnings"
    CurrentProfit -> "current-profit"


-- | 確定した報告書に残す名前。報告書の要約（ハッシュ）に入るので変えない。画面での名前は表示の側が決める。
derivedLabel :: DerivedLine -> Text
derivedLabel = \case
    NetProfit -> "当期純損益"
    RetainedEarnings -> "繰越利益（導出）"
    CurrentProfit -> "当期純損益"


-- | 行の鍵が、導いた行のものなら、その種類。科目の行は 'Nothing'。
derivedLineOf :: Text -> Maybe DerivedLine
derivedLineOf key = find ((== key) . derivedKey) [minBound .. maxBound]


-- | 表示行と、その子孫の行（親を子より先に並べる）。
figureWithDescendants :: Figure -> [Figure]
figureWithDescendants figure = figure : concatMap figureWithDescendants (figureChildren figure)


-- | 行の識別：科目の行は科目、導出した行は鍵。
figureLine :: Figure -> ReportLine
figureLine figure = maybe (DerivedLine (figureKey figure)) AccountLine (figureAccount figure)
