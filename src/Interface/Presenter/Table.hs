{- | プレゼンター：端末に出す文字の表（設計書 11.4）。

列の幅は全角を 2 桁として揃え、数値だけの列は右に寄せる。制御文字は、記録の値が端末の表示を乱さないように除く。
-}
module Interface.Presenter.Table
    ( renderTable
    )
where

import Brick.Widgets.Core (textWidth)
import Data.Char (isControl, isDigit)
import Data.List (transpose)
import Data.Text (Text)

import Data.Text qualified as T

import Interface.Catalog.Cli.Listing (columnGap, numericSymbols)
import Interface.Catalog.Retro (spaceText)


-- | 見出しと行（どの行も見出しと同じ数の欄を持つ）。
renderTable :: [Text] -> [[Text]] -> [Text]
renderTable header rows = map (T.stripEnd . T.intercalate columnGap . zipWith id aligned) (cleanHeader : cleanRows)
    where
        cleanHeader = map clean header
        cleanRows = map (map clean) rows
        clean = T.filter (not . isControl)
        aligned = map align (transpose (cleanHeader : cleanRows))
        align column =
            let
                width = maximum (0 : map textWidth column)
                pad cell = T.replicate (width - textWidth cell) spaceText
            in
                if all numeric (drop 1 column) then \cell -> pad cell <> cell else \cell -> cell <> pad cell
        -- 桁区切り・符号・値なしの印を含む数値
        numeric cell = not (T.any (\c -> c `notElem` numericSymbols && not (isDigit c)) cell)
