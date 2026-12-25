-- | TOML の値の読み取りの部品。
module Infrastructure.RuleData.Matcher
    ( valueAnnOf
    , refine
    , refineInt
    , enum
    , decimal
    )
where

import Data.Char (isDigit)
import Data.Text (Text)
import Toml.Schema (FromValue (..), Matcher, Value', failAt)

import Data.Text qualified as T
import Toml qualified


valueAnnOf :: Value' l -> l
valueAnnOf = Toml.valueAnn


refine :: String -> (Text -> Maybe a) -> Value' l -> Matcher l a
refine what f v = do
    t <- fromValue v
    maybe (failAt (valueAnnOf v) ("invalid " <> what <> ": " <> T.unpack t)) pure (f t)


refineInt :: String -> (Int -> Maybe a) -> Value' l -> Matcher l a
refineInt what f v = do
    n <- fromValue v
    maybe (failAt (valueAnnOf v) ("invalid " <> what <> ": " <> show n)) pure (f n)


enum :: String -> [(Text, a)] -> Value' l -> Matcher l a
enum what table v = do
    t <- fromValue v
    maybe (failAt (valueAnnOf v) ("unknown " <> what <> ": " <> T.unpack t)) pure (lookup t table)


-- | 10 進の文字列（例：@"0.8"@）を正確な有理数として読む。
decimal :: Value' l -> Matcher l Rational
decimal v = do
    t <- fromValue v
    case T.splitOn "." t of
        [whole] | digits whole -> pure (fromInteger (readInteger whole))
        [whole, fraction]
            | digits whole && digits fraction ->
                pure (fromInteger (readInteger (whole <> fraction)) / 10 ^ T.length fraction)
        _ -> failAt (valueAnnOf v) ("invalid decimal: " <> T.unpack t)
    where
        digits s = not (T.null s) && T.all isDigit s
        readInteger = T.foldl' (\n c -> n * 10 + toInteger (fromEnum c - fromEnum '0')) 0
