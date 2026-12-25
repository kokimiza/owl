-- | 引数の少ない照会の共通の読み方（設計書 11.2）。
module Interface.Cli.Listing.Syntax
    ( bare
    , single
    , optional
    , ordered
    , optionalNumber
    )
where

import Control.Monad (guard)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Text.Read (readMaybe)

import Data.Text qualified as T

import Interface.Cli.Args
import Interface.Cli.Listing.Type


bare :: Listing -> [String] -> Maybe (FilePath, Listing)
bare result args = do
    (book, a) <- parsed [] [] [] args
    guard (null (positional a))
    pure (book, result)


single :: (Text -> Listing) -> [String] -> Maybe (FilePath, Listing)
single make args = do
    (book, a) <- parsed [] [] [] args
    [target] <- Just (positional a)
    pure (book, make (T.pack target))


optional :: (Maybe Text -> Listing) -> [String] -> Maybe (FilePath, Listing)
optional make args = do
    (book, a) <- parsed [] [] [] args
    target <- case positional a of
        [] -> Just Nothing
        [one] -> Just (Just (T.pack one))
        _ -> Nothing
    pure (book, make target)


ordered :: Maybe Day -> Maybe Day -> Bool
ordered from to = and ((<=) <$> from <*> to)


optionalNumber :: String -> Args -> Maybe (Maybe Integer)
optionalNumber name a = traverse readMaybe (lookup name (valued a))
