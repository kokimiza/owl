-- | 法定保存と法令の規則の照会の構文（設計書 11.2）。
module Interface.Cli.Listing.Preservation
    ( preservation
    , rules
    )
where

import Control.Monad (guard)

import Interface.Cli.Args
import Interface.Cli.Listing.Type


preservation :: [String] -> Maybe (FilePath, Listing)
preservation args = do
    (book, a) <- parsed [] [] ["--evidence", "--period"] args
    guard (null (positional a))
    pure (book, PreservationStatus (text "--evidence" a) (text "--period" a))


rules :: [String] -> Maybe (FilePath, Listing)
rules args = do
    (book, a) <- parsed [] [] ["--show"] args
    guard (null (positional a))
    pure (book, LegalRules (text "--show" a))
