-- | 管理会計の画面に示す値。
module Interface.Presenter.Management.Budget.Screen
    ( ManagementScreen (..)
    , filled
    )
where

import Data.Text (Text)


data ManagementScreen = ManagementScreen {
    msTitle :: Text
    , msTabs :: [(Text, Bool)]
    , msContext :: [Text]
    -- ^ 対象・期間・単位・定義の明示（画面上部）。
    , msHeader :: [Text]
    , msRows :: [[Text]]
    , msDetails :: [[Text]]
    -- ^ 行ごとの詳細（選んだ行の下に示す）。
    , msEmpty :: Maybe Text
    , msMeters :: [(Text, Rational, Text)]
    -- ^ ラベル・比率・数値ラベル（100%超も数値で読める）。
    , msStacked :: [(Text, [(Text, Rational)])]
    -- ^ 構成比の積み上げ棒（題と、対象名・割合・金額の凡例）。
    , msSpark :: Maybe (Text, [Double], Text)
    -- ^ 推移（題・値・軸の説明）。
    , msBands :: [(Text, Double, Double, (Double, Double, Double), Maybe Double)]
    -- ^ 予測区間の帯（題・尺度下限・尺度上限・下限/中央値/上限・実績）。
    , msNotes :: [Text]
    -- ^ 集計・モデル・警告・前提などの注記。
    , msHelp :: [Text]
    , msDetailTitle :: Text
    }
    deriving stock (Eq, Show)


-- | 表と詳細を置く。行がないときに示す文があれば添える。
filled
    :: ManagementScreen -> [Text] -> [Text] -> [[Text]] -> [[Text]] -> Maybe Text -> ManagementScreen
filled screen context header rows details empty =
    screen {
        msContext = msContext screen <> context
        , msHeader = header
        , msRows = rows
        , msDetails = details
        , msEmpty = empty
        }
