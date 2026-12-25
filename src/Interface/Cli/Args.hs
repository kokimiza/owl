{- | コマンドの引数の読み方の部品（設計書 11.2）：位置引数・値を取るオプション・フラグに分け、
知らないオプションと二度指定したオプションを拒む。
-}
module Interface.Cli.Args
    ( Args (..)
    , parsed
    , parsedFilled
    , only
    , bookOnly
    , text
    , required
    , day
    , optionalDay
    , number
    , many
    , flag
    , percentage
    , dayRange
    )
where

import Control.Monad (guard)
import Data.Char (isDigit)
import Data.List (isPrefixOf)
import Data.Maybe (fromMaybe)
import Data.Ratio ((%))
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Text.Read (readMaybe)

import Data.Text qualified as T

import Domain.Shared.Text (isBlank)


-- | 位置引数と、値を取るオプション（繰り返してよい）と、値を取らないフラグ。
data Args = Args {
    positional :: [String]
    , valued :: [(String, String)]
    , flags :: [String]
    }


-- | 引数を分ける。値を取らないフラグは呼び出し側が名指しする。
splitArgs :: [String] -> [String] -> Maybe Args
splitArgs known = \case
    [] -> Just (Args [] [] [])
    a : rest
        | a `elem` known -> (\r -> r {flags = a : flags r}) <$> splitArgs known rest
    a : v : rest
        | isOption a
        , not (isOption v) ->
            (\r -> r {valued = (a, v) : valued r}) <$> splitArgs known rest
    a : rest
        | not (isOption a) -> (\r -> r {positional = a : positional r}) <$> splitArgs known rest
    _ -> Nothing
    where
        isOption = ("--" `isPrefixOf`)


-- | 引数を分け、知らないオプションと二度指定したオプション（繰り返せるものを除く）を拒む。
parsed :: [String] -> [String] -> [String] -> [String] -> Maybe (FilePath, Args)
parsed known repeatable options args = do
    a <- splitArgs known args
    let
        names = map fst (valued a)
    guard (all (`elem` ("--book" : options <> repeatable)) names)
    guard (and [length (filter (== n) names) <= 1 | n <- names, n `notElem` repeatable])
    pure (fromMaybe "." (lookup "--book" (valued a)), a)


-- | 'parsed' に加えて、空の値を拒む。
parsedFilled :: [String] -> [String] -> [String] -> [String] -> Maybe (FilePath, Args)
parsedFilled known repeatable options args = do
    (book, a) <- parsed known repeatable options args
    guard (not (any (null . snd) (valued a)))
    pure (book, a)


-- | 使ったオプションとフラグが、@--book@ のほかは、名指ししたものだけか。
only :: [String] -> Args -> Maybe ()
only allowed a = guard (all (`elem` ("--book" : allowed)) (map fst (valued a) <> flags a))


-- | 帳簿の指定だけを受け付けるコマンド。
bookOnly :: [String] -> Maybe FilePath
bookOnly args = do
    (book, a) <- parsed [] [] [] args
    book <$ guard (null (positional a))


text :: String -> Args -> Maybe Text
text name a = T.pack <$> lookup name (valued a)


required :: String -> Args -> Maybe Text
required name a = text name a >>= \t -> t <$ guard (not (isBlank t))


day :: String -> Args -> Maybe Day
day name a = lookup name (valued a) >>= readMaybe


optionalDay :: String -> Args -> Maybe (Maybe Day)
optionalDay name a = traverse readMaybe (lookup name (valued a))


number :: Read n => String -> Args -> Maybe n
number name a = lookup name (valued a) >>= readMaybe


many :: String -> Args -> [Text]
many name a = [T.pack v | (n, v) <- valued a, n == name]


flag :: String -> Args -> Bool
flag name a = name `elem` flags a


-- | 始まりと終わりの日。どちらも省けるが、逆順は受け付けない。
dayRange :: String -> String -> Args -> Maybe (Maybe Day, Maybe Day)
dayRange from to a = do
    start <- optionalDay from a
    end <- optionalDay to a
    (start, end) <$ guard (all (\s -> all (s <=) end) start)


-- | 割合（%）。小数をそのままの値で読む（浮動小数点数を通さない）。
percentage :: String -> Maybe Rational
percentage word = case break (== '.') word of
    (whole, "") | digits whole -> (% 100) <$> readMaybe whole
    (whole, '.' : decimals)
        | digits whole && digits decimals ->
            (% (100 * 10 ^ length decimals)) <$> readMaybe (whole <> decimals)
    _ -> Nothing
    where
        digits part = not (null part) && all isDigit part
