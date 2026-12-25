-- | 文言：予定に使う数と記号。
module Interface.Catalog.Contract.Schedule.Number
    ( scheduleDocumentKind
    , plusSign
    , percentText
    , decimalText
    , signedText
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Interface.Catalog.Journal.JournalList (groupDigits)


-- | 書き出す文書の種類。言語によらない。
scheduleDocumentKind :: Text
scheduleDocumentKind = "loan-schedule"


plusSign :: Text
plusSign = " + "


-- | 利率。3/100 を @3%@ と示す。
percentText :: Rational -> Text
percentText yearly = decimalText 6 (yearly * 100) <> "%"


-- | 指定の桁までの小数（0 以上の値）。続きがあれば @…@ を付け、丸めたように見せない。
decimalText :: Int -> Rational -> Text
decimalText places value = groupDigits whole <> fraction <> (if rest == 0 then "" else "…")
    where
        scale = 10 ^ places
        (scaled, rest) = properFraction (value * fromInteger scale) :: (Integer, Rational)
        (whole, part) = scaled `divMod` scale
        digits = T.dropWhileEnd (== '0') (T.justifyRight places '0' (T.show part))
        fraction = if T.null digits then "" else "." <> digits


-- | 符号を付けた差。同じなら 0。
signedText :: Integer -> Text
signedText n = (if n > 0 then "+" else if n < 0 then "-" else "") <> groupDigits (abs n)
